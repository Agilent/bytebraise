use crate::Value;
use crate::errors::{DataSmartError, DataSmartResult};
use crate::petgraph2::DataSmart;
use crate::variable_parser::ExactKey;
use anyhow::Context;
use bytebraise_util::split::contains_words;
use pyo3::IntoPyObjectExt;
use pyo3::exceptions::{PyNotImplementedError, PyRuntimeError, PySyntaxError};
use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use pyo3::types::IntoPyDict;
use scopeguard::defer;
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::ffi::CString;
use std::path::Path;
use std::rc::Rc;

mod fixups;
mod method_pool;
pub use method_pool::compile_function;

pub(crate) fn eval_inline(data: &DataSmart, expression: &str) -> DataSmartResult<String> {
    Python::attach(|py| {
        static SETUP: PyOnceLock<()> = PyOnceLock::new();
        let sys = py.import("sys")?;
        SETUP.get_or_try_init(py, || -> DataSmartResult<()> {
            sys.setattr(
                "argv",
                vec![std::env::current_exe()?.to_string_lossy().into_owned()],
            )?;
            Ok(())
        })?;

        let globals = [
            ("os", py.import("os")?),
            ("bb", bb_module(py)?),
            ("time", py.import("time")?),
            ("sys", sys),
            ("__builtins__", py.import("builtins")?),
        ]
        .into_py_dict(py)?;
        globals.update(method_pool::method_pool(py).as_mapping())?;

        let view = Rc::new(RefCell::new(Some(data.python_read_handle())));
        defer! { view.borrow_mut().take(); }
        let d = Py::new(
            py,
            PyDataSmart {
                data: Rc::clone(&view),
            },
        )?;
        let locals = [("d", d)].into_py_dict(py)?;
        let code = CString::new(expression[3..expression.len() - 1].trim()).map_err(PyErr::from)?;

        match py.eval(&code, Some(&globals), Some(&locals)) {
            Ok(result) => Ok(result.str()?.to_str()?.to_owned()),
            Err(error) if error.is_instance_of::<PySyntaxError>(py) => {
                let message = error.value(py).str()?;
                let message = message.to_str()?;
                if message.contains("EOL while scanning string literal")
                    || message.starts_with("unterminated string literal")
                {
                    return Ok(expression.to_owned());
                }

                Err(DataSmartError::PythonSyntaxError { source: error }.into())
            }
            Err(error) => {
                if let Some(traceback) = error
                    .traceback(py)
                    .and_then(|traceback| traceback.format().ok())
                {
                    return Err(anyhow::Error::from(error).context(traceback));
                }

                Err(error.into())
            }
        }
    })
}

// TODO: Support `d.setVar()` during inline expansion for helpers such as `bb.fetch.get_autorev`.
#[pyclass(unsendable)]
struct PyDataSmart {
    data: Rc<RefCell<Option<DataSmart>>>,
}

#[allow(non_snake_case)]
#[pymethods]
impl PyDataSmart {
    #[pyo3(signature = (var, expand = true, noweakdefault = false, parsing = false))]
    fn getVar(
        &self,
        var: &str,
        expand: bool,
        noweakdefault: bool,
        parsing: bool,
    ) -> PyResult<Option<Value>> {
        self.read(|data| {
            Ok(data
                .get_var_value(var, parsing, expand, noweakdefault)
                .with_context(|| format!("Python getVar: {var}"))?)
        })
    }

    #[pyo3(signature = (var, flag, expand = true, noweakdefault = false, parsing = false, retparser = false))]
    fn getVarFlag(
        &self,
        var: &str,
        flag: &str,
        expand: bool,
        noweakdefault: bool,
        parsing: bool,
        retparser: bool,
    ) -> PyResult<Option<Value>> {
        if retparser {
            return Err(PyNotImplementedError::new_err("getVarFlag retparser"));
        }

        self.read(|data| {
            Ok(if flag == "_content" {
                data.get_var_value(var, parsing, expand, noweakdefault)
            } else {
                data.get_var_flag_value(var, flag, expand, noweakdefault)
            }
            .with_context(|| format!("Python getVarFlag: {var}[{flag}]"))?)
        })
    }

    #[pyo3(signature = (var, expand = None, internalflags = false))]
    fn getVarFlags(
        &self,
        var: &str,
        expand: Option<&Bound<'_, PyAny>>,
        internalflags: bool,
    ) -> PyResult<Option<HashMap<String, Value>>> {
        let expand = match expand {
            Some(flags) if flags.is_truthy()? => Some(
                flags
                    .try_iter()?
                    .map(|flag| flag?.extract())
                    .collect::<PyResult<HashSet<String>>>()?,
            ),
            _ => None,
        };
        self.read(|data| {
            let flags = data.get_var_flags(var, expand.as_ref(), internalflags)?;
            Ok((!flags.is_empty()).then_some(flags))
        })
    }

    #[pyo3(signature = (s, varname = None))]
    fn expand(&self, s: &str, varname: Option<&str>) -> PyResult<String> {
        let name = varname.map(|var| (ExactKey::new(var), None));
        self.read(|data| Ok(data.expand_named(s, name)?))
    }
}

impl PyDataSmart {
    fn read<T>(&self, f: impl FnOnce(&DataSmart) -> PyResult<T>) -> PyResult<T> {
        let data = self.data.borrow();
        f(data.as_ref().ok_or_else(|| {
            PyRuntimeError::new_err("datastore view was used outside its expansion")
        })?)
    }
}

fn bb_module(py: Python<'_>) -> PyResult<Bound<'_, PyModule>> {
    static BB: PyOnceLock<Py<PyModule>> = PyOnceLock::new();
    let module = BB.get_or_try_init(py, || -> PyResult<_> {
        let bb = PyModule::new(py, "bb")?;
        let utils = PyModule::new(py, "utils")?;
        utils.add_function(wrap_pyfunction!(which, &utils)?)?;
        utils.add_function(wrap_pyfunction!(contains, &utils)?)?;
        bb.add_submodule(&utils)?;

        let parse = PyModule::new(py, "parse")?;
        parse.add_function(wrap_pyfunction!(vars_from_file, &parse)?)?;
        bb.add_submodule(&parse)?;

        Ok(bb.unbind())
    })?;
    Ok(module.bind(py).clone())
}

#[pyfunction]
#[pyo3(signature = (path, item, direction = 0, history = false, executable = false))]
fn which(path: Option<&str>, item: &str, direction: u8, history: bool, executable: bool) -> String {
    let _ = (path, item, direction, history, executable);
    // The existing Python proof of concept does not search paths yet.
    String::new()
}

#[pyfunction]
fn contains<'a>(
    variable: &str,
    checkvalues: &str,
    truevalue: &'a str,
    falsevalue: &'a str,
    d: &PyDataSmart,
) -> PyResult<&'a str> {
    d.read(|data| {
        let value = data.get_var(variable, false, true, false)?;
        let matches = value
            .as_deref()
            .is_some_and(|value| contains_words(value, checkvalues));
        Ok(if matches { truevalue } else { falsevalue })
    })
}

#[pyfunction]
#[pyo3(signature = (file_name, _d))]
fn vars_from_file(
    file_name: Option<&str>,
    _d: &PyDataSmart,
) -> PyResult<(Option<String>, Option<String>, Option<String>)> {
    let file_name = file_name.map(Path::new);
    let stem = file_name
        .filter(|path| {
            matches!(
                path.extension().and_then(|ext| ext.to_str()),
                Some("bb" | "bbappend")
            )
        })
        .and_then(Path::file_stem)
        .and_then(|stem| stem.to_str());
    let Some(stem) = stem else {
        return Ok((None, None, None));
    };

    let mut parts = stem.split('_');
    let values = (
        parts.next().map(str::to_owned),
        parts.next().map(str::to_owned),
        parts.next().map(str::to_owned),
    );
    if parts.next().is_some() {
        return Err(PyRuntimeError::new_err("too many underscores in file"));
    }

    Ok(values)
}

impl<'py> IntoPyObject<'py> for Value {
    type Target = PyAny;
    type Output = Bound<'py, PyAny>;
    type Error = PyErr;

    fn into_pyobject(self, py: Python<'py>) -> PyResult<Self::Output> {
        match self {
            Self::Text(text) => text.into_bound_py_any(py),
            Self::Bool(value) => value.into_bound_py_any(py),
            Self::Integer(value) => value.into_bound_py_any(py),
        }
    }
}
