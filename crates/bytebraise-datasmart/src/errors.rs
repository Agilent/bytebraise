#[cfg(feature = "python")]
use pyo3::{PyErr, exceptions::PyRuntimeError};
use thiserror::Error;

#[derive(Error, Debug)]
pub enum DataSmartError {
    #[error("Expected text for {key}, found {actual}")]
    ExpectedText { key: String, actual: &'static str },

    #[error("")]
    #[cfg(feature = "python")]
    PythonSyntaxError { source: pyo3::PyErr },

    #[error("A variable references itself")]
    RecursiveReferenceError { var: String },
}

pub type DataSmartResult<T> = anyhow::Result<T>;

#[cfg(feature = "python")]
impl From<DataSmartError> for PyErr {
    // TODO: more specific error types
    fn from(err: DataSmartError) -> PyErr {
        PyRuntimeError::new_err(err.to_string())
    }
}
