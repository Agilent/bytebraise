use crate::python::fixups::methods::fixup_oe_import;
use pyo3::prelude::*;
use pyo3::sync::PyOnceLock;
use pyo3::types::PyDict;
use std::ffi::CString;

pub fn compile_function<C: AsRef<str>>(name: &str, code: C) -> PyResult<()> {
    let mut code = code.as_ref().to_string();
    let name = name.trim();

    if name == "oe_import" {
        fixup_oe_import(&mut code);
    }

    let code = CString::new(code)?;
    Python::attach(|py| {
        let function = PyModule::from_code(py, &code, c"", c"")?.getattr(name)?;
        method_pool(py).set_item(name, function)
    })
}

pub fn method_pool<'py>(py: Python<'py>) -> &'py Bound<'py, PyDict> {
    METHOD_POOL
        .get_or_init(py, || PyDict::new(py).unbind())
        .bind(py)
}

static METHOD_POOL: PyOnceLock<Py<PyDict>> = PyOnceLock::new();
