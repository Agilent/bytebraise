use crate::variable_operation::Operator;
use crate::variable_parser::StatementNode2;
use std::cell::RefCell;
use std::cmp::Ordering;
use std::fmt::{Display, Formatter};

#[derive(Debug)]
pub(crate) struct Variable {
    pub(crate) name: String,
    // Canonical statement order. Evaluation derives its priority heap from this sequence.
    pub(crate) statements: Vec<StatementNode2>,
    pub(crate) cached_value: RefCell<Option<String>>,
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
            cached_value: RefCell::new(None),
        }
    }
}

#[derive(Debug, Clone)]
pub struct ResolvedOperation<'a> {
    pub(crate) stmt: &'a StatementNode2,
}

impl<'a> Ord for ResolvedOperation<'a> {
    fn cmp(&self, other: &Self) -> Ordering {
        let left = self.stmt.resolved_operator();
        let right = other.stmt.resolved_operator();
        match (left, right) {
            // The FIFO heap preserves declaration order for immediate operations.
            (Operator::Normal(_), Operator::Normal(_)) => Ordering::Equal,
            _ => left.cmp(&right),
        }
    }
}

impl PartialEq for ResolvedOperation<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other).is_eq()
    }
}

impl Eq for ResolvedOperation<'_> {}

impl<'a> PartialOrd for ResolvedOperation<'a> {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}
