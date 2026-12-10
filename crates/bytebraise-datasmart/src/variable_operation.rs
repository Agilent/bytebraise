use crate::Value;
use crate::errors::DataSmartResult;
use derive_more::From;
use std::cmp::Ordering;

#[derive(Eq, PartialEq, Debug, Copy, Clone, Hash)]
pub enum NormalOperator {
    WeakDefault,
    Default,
    Assign,
    PlusEqual,
    EqualPlus,
    DotEqual,
    EqualDot,
}

impl NormalOperator {
    /// `=` and `??=` return the supplied text. `?=` returns it when the variable or flag
    /// has no explicit value and returns `None` to skip the write otherwise.
    /// Concatenation appends or prepends the supplied text to the previous explicit value,
    /// using an empty string when that value is absent.
    pub(crate) fn evaluate_rhs(
        self,
        rhs: String,
        explicit_value: impl Fn() -> DataSmartResult<Option<Value>>,
    ) -> DataSmartResult<Option<String>> {
        let explicit_text = || {
            explicit_value().map(|value| value.map(Value::into_metadata_text).unwrap_or_default())
        };
        let value = match self {
            Self::Default if explicit_value()?.is_some() => return Ok(None),
            Self::Assign | Self::WeakDefault | Self::Default => rhs,
            Self::PlusEqual => format!("{} {rhs}", explicit_text()?),
            Self::EqualPlus => format!("{rhs} {}", explicit_text()?),
            Self::DotEqual => format!("{}{rhs}", explicit_text()?),
            Self::EqualDot => format!("{rhs}{}", explicit_text()?),
        };
        Ok(Some(value))
    }
}

#[derive(Eq, PartialEq, Debug, Copy, Clone, Hash)]
pub enum OverrideOperator {
    Append,
    Prepend,
    Remove,
}

#[derive(Eq, PartialEq, Debug, Copy, Clone, Hash, From)]
pub enum Operator {
    Normal(NormalOperator),
    Override(OverrideOperator),
}

impl Operator {
    pub fn is_override_operator(&self) -> bool {
        matches!(self, Self::Override(_))
    }

    fn order_value(&self) -> u8 {
        match self {
            Self::Normal(normal) => match normal {
                NormalOperator::Assign
                | NormalOperator::PlusEqual
                | NormalOperator::EqualPlus
                | NormalOperator::DotEqual
                | NormalOperator::EqualDot => 1,
                // ?=
                NormalOperator::Default => 2,
                // ??=
                NormalOperator::WeakDefault => 3,
            },
            Self::Override(op) => match op {
                // :remove
                OverrideOperator::Append => 4,
                // :prepend
                OverrideOperator::Prepend => 5,
                // :remove
                OverrideOperator::Remove => 6,
            },
        }
    }
}

impl Ord for Operator {
    fn cmp(&self, other: &Self) -> Ordering {
        self.order_value().cmp(&other.order_value())
    }
}

impl PartialOrd for Operator {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}
