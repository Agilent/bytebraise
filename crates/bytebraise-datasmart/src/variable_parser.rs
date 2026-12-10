use crate::variable_operation::OverrideOperator;
use crate::variable_parser::VariableExpressionKind::{Assignment, OverrideOperation};
use indexmap::IndexSet;
use itertools::Itertools;
use regex::Regex;
use std::borrow::Borrow;
use std::sync::LazyLock;

pub(crate) fn parse_variable<V: AsRef<str>>(var: V) -> VariableExpression {
    let var = var.as_ref();
    let captures = SETVAR_REGEX.captures(var);
    let key = captures
        .as_ref()
        .map_or(var, |captures| captures.name("base").unwrap().as_str());
    let (var_base, scope) = split_scope(ExactKey(key));

    let kind = if let Some(captures) = captures {
        let operator = match captures.name("keyword").unwrap().as_str() {
            ":append" => OverrideOperator::Append,
            ":prepend" => OverrideOperator::Prepend,
            ":remove" => OverrideOperator::Remove,
            _ => unreachable!(),
        };
        let filter = captures
            .name("add")
            .into_iter()
            .flat_map(|value| value.as_str().split(':'))
            .filter(|part| !part.is_empty())
            .map(String::from)
            .collect();

        OverrideOperation { operator, filter }
    } else {
        Assignment
    };

    VariableExpression {
        var_base,
        scope,
        kind,
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct VariableExpression {
    pub(crate) var_base: BaseKey,
    /// Override components that qualify the owning variable.
    pub(crate) scope: Vec<String>,
    pub(crate) kind: VariableExpressionKind,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) enum VariableExpressionKind {
    /// e.g. B:scope:append:filter = "V"
    OverrideOperation {
        /// The override operator embedded in the variable expression - different from the
        /// operator of the parent statement, which is =, +=, =+, etc.
        operator: OverrideOperator,
        /// Sequence conforming to [^A-Z]*
        /// In real bitbake, this is called the 'add' group in __setvar_regexp__.
        filter: IndexSet<String>,
    },
    /// e.g. B = "V"
    ///      B:scope = "V"
    Assignment,
}

pub(crate) fn scoped_key(base: &BaseKey, scope: &[String]) -> ExactKey {
    ExactKey(
        std::iter::once(base.0.as_str())
            .chain(scope.iter().map(String::as_str))
            .join(":"),
    )
}

/// Split a literal key into its base and qualifying override components.
pub(crate) fn split_scope(ExactKey(key): ExactKey<&str>) -> (BaseKey, Vec<String>) {
    let parts = key.split(':').collect_vec();
    let scope_start = parts[1..]
        .iter()
        .rposition(|part| !BITBAKE_OVERRIDE_REGEX.is_match(part))
        .map_or(1, |index| index + 2);
    let var_base = BaseKey(parts[..scope_start].join(":"));
    let scope = parts[scope_start..]
        .iter()
        .copied()
        .map(String::from)
        .collect();
    (var_base, scope)
}

/// The declaration key with its qualifying override scope separated out.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub(crate) struct BaseKey(String);

/// A complete variable key, including any colon-separated components.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub(crate) struct ExactKey<S = String>(S);

impl<S: AsRef<str>> ExactKey<S> {
    pub(crate) fn new(key: S) -> Self {
        Self(key)
    }

    pub(crate) fn as_str(&self) -> &str {
        self.0.as_ref()
    }

    pub(crate) fn into_inner(self) -> S {
        self.0
    }
}

impl ExactKey {
    pub(crate) fn as_borrowed(&self) -> ExactKey<&str> {
        ExactKey(self.as_str())
    }
}

impl ExactKey<&str> {
    pub(crate) fn to_owned(self) -> ExactKey {
        ExactKey(self.0.to_owned())
    }
}

impl Borrow<str> for ExactKey {
    fn borrow(&self) -> &str {
        self.as_str()
    }
}

pub(crate) static BITBAKE_OVERRIDE_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"^[a-z0-9]+").unwrap());

static SETVAR_REGEX: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"^(?P<base>.*?)(?P<keyword>:append|:prepend|:remove)(?::(?P<add>[^A-Z]*))?$")
        .unwrap()
});

#[cfg(test)]
mod test {
    use crate::variable_operation::OverrideOperator;
    use crate::variable_parser::{
        BaseKey, VariableExpression, VariableExpressionKind, parse_variable,
    };
    use bytebraise_util::split::split_filter_empty;
    use pretty_assertions::assert_eq;

    macro_rules! v_operator {
        (append) => {
            OverrideOperator::Append
        };
        (prepend) => {
            OverrideOperator::Prepend
        };
        (remove) => {
            OverrideOperator::Remove
        };
    }

    macro_rules! v {
        // Assignment
        ($var:expr) => {
            VariableExpression {
                var_base: BaseKey(String::from($var)),
                scope: vec![],
                kind: VariableExpressionKind::Assignment,
            }
        };
        ($var:expr, scope=$scope:expr) => {
            VariableExpression {
                var_base: BaseKey(String::from($var)),
                scope: split_filter_empty($scope, ":").map(String::from).collect(),
                kind: VariableExpressionKind::Assignment,
            }
        };
        // Override operation
        ($var:expr, scope=$scope:expr, $op:tt) => {
            v!($var, scope = $scope, $op, filter = "")
        };
        ($var:expr, $op:tt, filter=$filter:expr) => {
            v!($var, scope = "", $op, filter = $filter)
        };
        ($var:expr, $op:tt) => {
            v!($var, scope = "", $op, filter = "")
        };
        ($var:expr, scope=$scope:expr, $op:tt, filter=$filter:expr) => {
            VariableExpression {
                var_base: BaseKey(String::from($var)),
                scope: split_filter_empty($scope, ":").map(String::from).collect(),
                kind: VariableExpressionKind::OverrideOperation {
                    operator: v_operator!($op),
                    filter: split_filter_empty($filter, ":").map(String::from).collect(),
                },
            }
        };
    }

    #[test]
    fn test1() {
        assert_eq!(parse_variable("A"), v! {"A"});
        assert_eq!(parse_variable("A:A"), v! {"A:A"});
        assert_eq!(parse_variable("A:a"), v!("A", scope = "a"));
        assert_eq!(parse_variable("A:A:a"), v!("A:A", scope = "a"));
        assert_eq!(
            parse_variable("ALTERNATIVE:ncurses-tools:class-target"),
            v!("ALTERNATIVE", scope = "ncurses-tools:class-target")
        );
        assert_eq!(
            parse_variable("TEST:some_val"),
            v!("TEST", scope = "some_val")
        );
        assert_eq!(
            parse_variable("VERSION:pn-${PN}"),
            v!("VERSION", scope = "pn-${PN}")
        );
        assert_eq!(
            parse_variable("A:A:append:a"),
            v!("A:A", append, filter = "a")
        );
        assert_eq!(
            parse_variable("A:A:a:append:a"),
            v!("A:A", scope = "a", append, filter = "a")
        );
        assert_eq!(
            parse_variable("A:A:a:b:append:a"),
            v!("A:A", scope = "a:b", append, filter = "a")
        );
        assert_eq!(
            parse_variable("A:A:a:b:append:a:b"),
            v!("A:A", scope = "a:b", append, filter = "a:b")
        );
        assert_eq!(parse_variable("A:append:a"), v!("A", append, filter = "a"));
        assert_eq!(
            parse_variable("A:append:X:prepend:y"),
            v!("A:append:X", prepend, filter = "y")
        );
        assert_eq!(parse_variable("A:append:"), v!("A", append));
        assert_eq!(
            parse_variable("TEST:${PN}:append:pn-gizmo-${MACHINE}"),
            v!("TEST:${PN}", scope = "append:pn-gizmo-${MACHINE}")
        );
        assert_eq!(
            parse_variable("TEST:gizmo:append:pn-gizmo-qemux86"),
            v!("TEST", scope = "gizmo", append, filter = "pn-gizmo-qemux86")
        );

        assert_eq!(
            parse_variable("A:A:t:p:${P}:t:p"),
            v!("A:A:t:p:${P}", scope = "t:p")
        );
        assert_eq!(
            parse_variable("A:A:t:p:${p}:t:p"),
            v!("A:A:t:p:${p}", scope = "t:p")
        );

        assert_eq!(
            parse_variable("B:a:${Q}:append:${P}"),
            v!("B:a:${Q}:append:${P}")
        );
        assert_eq!(
            parse_variable("B:a:${q}:append:${P}"),
            v!("B:a:${q}:append:${P}")
        );
        assert_eq!(
            parse_variable("B:a:${q}:t:append:${P}:p"),
            v!("B:a:${q}:t:append:${P}", scope = "p")
        );

        assert_eq!(
            parse_variable("B:a:${q}:t:append:${p}:p"),
            v!("B:a:${q}", scope = "t", append, filter = "${p}:p")
        );
    }
}
