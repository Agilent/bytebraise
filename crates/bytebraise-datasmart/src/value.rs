use crate::errors::DataSmartError;

/// A value stored in a DataSmart variable or flag.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub enum Value {
    Text(String),
    Bool(bool),
    Integer(i64),
}

impl Value {
    pub(crate) fn into_text(self, key: impl FnOnce() -> String) -> Result<String, DataSmartError> {
        match self {
            Self::Text(text) => Ok(text),
            _ => Err(self.expected_text(key())),
        }
    }

    // BitBake's metadata concatenation operators format the previous value or an empty string.
    pub(crate) fn into_metadata_text(self) -> String {
        match self {
            Self::Text(text) => text,
            Self::Bool(false) | Self::Integer(0) => String::new(),
            Self::Bool(true) => "True".to_owned(),
            Self::Integer(number) => number.to_string(),
        }
    }

    pub(crate) fn require_text(&self, key: &str) -> Result<&str, DataSmartError> {
        self.as_str()
            .ok_or_else(|| self.expected_text(key.to_owned()))
    }

    /// Borrow the contents of a text value.
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Self::Text(text) => Some(text),
            _ => None,
        }
    }

    pub(crate) fn expected_text(&self, key: String) -> DataSmartError {
        let actual = match self {
            Self::Text(_) => "text",
            Self::Bool(_) => "boolean",
            Self::Integer(_) => "integer",
        };
        DataSmartError::ExpectedText { key, actual }
    }
}

impl From<String> for Value {
    fn from(text: String) -> Self {
        Self::Text(text)
    }
}

impl From<&str> for Value {
    fn from(text: &str) -> Self {
        Self::Text(text.to_owned())
    }
}
