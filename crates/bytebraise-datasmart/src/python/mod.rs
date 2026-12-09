// PyO3 0.19 generates argument extraction without explicit unsafe blocks.
#![allow(unsafe_op_in_unsafe_fn)]

use crate::Value;
use crate::errors::{DataSmartError, DataSmartResult};
use crate::petgraph2::DataSmart;
use anyhow::Context;
use pyo3::exceptions::{PyNotImplementedError, PyRuntimeError, PySyntaxError};
use pyo3::once_cell::GILOnceCell;
use pyo3::prelude::*;
use pyo3::types::IntoPyDict;
use scopeguard::defer;
use std::cell::RefCell;
use std::collections::HashSet;
use std::path::Path;
use std::rc::Rc;

mod fixups;
mod method_pool;

pub use method_pool::compile_function;

#[pyclass(unsendable)]
struct PyDataSmart {
    data: Rc<RefCell<Option<DataSmart>>>,
}

impl PyDataSmart {
    fn read<T>(&self, f: impl FnOnce(&DataSmart) -> PyResult<T>) -> PyResult<T> {
        let data = self.data.borrow();
        f(data.as_ref().ok_or_else(|| {
            PyRuntimeError::new_err("datastore view was used outside its expansion")
        })?)
    }
}

#[allow(non_snake_case)]
#[pymethods]
impl PyDataSmart {
    #[pyo3(signature = (var, expand = true, noweakdefault = false, parsing = false))]
    fn getVar(
        &self,
        py: Python<'_>,
        var: &str,
        expand: bool,
        noweakdefault: bool,
        parsing: bool,
    ) -> PyResult<PyObject> {
        self.read(|data| {
            let value = data
                .get_var_value(var, parsing, expand, noweakdefault)
                .with_context(|| format!("Python getVar: {var}"))?;
            Ok(value.into_py(py))
        })
    }

    #[pyo3(signature = (var, flag, expand = true, noweakdefault = false, parsing = false, retparser = false))]
    fn getVarFlag(
        slf: PyRef<'_, Self>,
        var: &str,
        flag: &str,
        expand: bool,
        noweakdefault: bool,
        parsing: bool,
        retparser: bool,
    ) -> PyResult<PyObject> {
        if retparser {
            return Err(PyNotImplementedError::new_err("getVarFlag retparser"));
        }

        slf.read(|data| {
            let value = if flag == "_content" {
                data.get_var_value(var, parsing, expand, noweakdefault)
            } else {
                data.get_var_flag_value(var, flag, expand, noweakdefault)
            }
            .with_context(|| format!("Python getVarFlag: {var}[{flag}]"))?;
            Ok(value.into_py(slf.py()))
        })
    }

    #[pyo3(signature = (var, expand = None, internalflags = false))]
    fn getVarFlags(
        &self,
        py: Python<'_>,
        var: &str,
        expand: Option<&PyAny>,
        internalflags: bool,
    ) -> PyResult<PyObject> {
        let expand = match expand {
            Some(flags) if flags.is_true()? => Some(
                flags
                    .iter()?
                    .map(|flag| flag?.extract())
                    .collect::<PyResult<HashSet<String>>>()?,
            ),
            _ => None,
        };
        self.read(|data| {
            let flags = data.get_var_flags(var, expand.as_ref(), internalflags)?;
            if flags.is_empty() {
                return Ok(py.None());
            }

            Ok(flags.into_py(py))
        })
    }

    #[pyo3(signature = (s, varname = None))]
    fn expand(&self, s: &str, varname: Option<&str>) -> PyResult<String> {
        self.read(|data| Ok(data.expand_named(s, varname.map(|var| (var, None)))?))
    }
}

impl IntoPy<PyObject> for Value {
    fn into_py(self, py: Python<'_>) -> PyObject {
        match self {
            Self::Text(text) => text.into_py(py),
            Self::Bool(value) => value.into_py(py),
            Self::Integer(value) => value.into_py(py),
        }
    }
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
        Ok(if data.contains_words(variable, checkvalues)? {
            truevalue
        } else {
            falsevalue
        })
    })
}

fn bb_module(py: Python<'_>) -> PyResult<&PyModule> {
    static BB: GILOnceCell<Py<PyModule>> = GILOnceCell::new();
    let module = BB.get_or_try_init(py, || -> PyResult<_> {
        let bb = PyModule::new(py, "bb")?;
        let utils = PyModule::new(py, "utils")?;
        utils.add_function(wrap_pyfunction!(which, utils)?)?;
        utils.add_function(wrap_pyfunction!(contains, utils)?)?;
        bb.add_submodule(utils)?;

        let parse = PyModule::new(py, "parse")?;
        parse.add_function(wrap_pyfunction!(vars_from_file, parse)?)?;
        bb.add_submodule(parse)?;

        Ok(bb.into())
    })?;
    Ok(module.as_ref(py))
}

pub(crate) fn eval_inline(data: &DataSmart, expression: &str) -> DataSmartResult<String> {
    Python::with_gil(|py| {
        static SETUP: GILOnceCell<()> = GILOnceCell::new();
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
        .into_py_dict(py);
        for (name, function) in method_pool::method_pool(py) {
            globals.set_item(name, function)?;
        }

        let view = Rc::new(RefCell::new(Some(data.python_read_handle())));
        defer! { view.borrow_mut().take(); }
        let d = Py::new(
            py,
            PyDataSmart {
                data: Rc::clone(&view),
            },
        )?;
        let locals = [("d", d)].into_py_dict(py);

        match py.eval(
            expression[3..expression.len() - 1].trim(),
            Some(globals),
            Some(locals),
        ) {
            Ok(result) => Ok(result.str()?.to_str()?.to_owned()),
            Err(error) if error.is_instance_of::<PySyntaxError>(py) => {
                let message = error.value(py).str()?.to_str()?;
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
