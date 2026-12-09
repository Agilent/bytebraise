use crate::variable_parser::StatementNode2;
use std::fmt::{Display, Formatter};

#[derive(Clone, Debug)]
pub(crate) struct Variable {
    pub(crate) name: String,
    // Canonical declaration order for this variable and its override scopes.
    pub(crate) statements: Vec<StatementNode2>,
}

impl Display for Variable {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.name)
    }
}

impl Variable {
    pub(crate) fn new<T: Into<String>>(name: T) -> Variable {
        Variable {
            name: name.into(),
            statements: Vec::new(),
        }
    }
}
