use super::{DataSmart, Dependency};
use crate::{errors::DataSmartError, evaluate::eval, macros::get_var};

fn cached(data: &DataSmart, key: Dependency<'_>) -> Option<Option<String>> {
    let cache = data.expansion_cache.borrow();
    cache.value(cache.index(key)?).cloned()
}

#[test]
fn writes_invalidate_transitive_dependents_of_a_cached_lookup() {
    let mut d = eval(
        r#"
A = "${B}"
B = "${C}"
C = "first"
"#,
    );

    assert_eq!(get_var!(&d, "B").unwrap().as_deref(), Some("first"));
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("first"));

    d.set_var("UNRELATED", "other", true).unwrap();
    assert_eq!(
        cached(&d, Dependency::Variable("A")),
        Some(Some("first".into()))
    );
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("first"));

    d.set_var("C", "second", true).unwrap();
    for name in ["A", "B", "C"] {
        assert_eq!(cached(&d, Dependency::Variable(name)), None);
    }
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("second"));
}

#[test]
fn defining_a_missing_variable_invalidates_its_cached_dependents() {
    let mut d = eval(r#"A = "${MISSING}""#);
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("${MISSING}"));
    assert_eq!(cached(&d, Dependency::Variable("MISSING")), Some(None));

    d.set_var("MISSING", "defined", true).unwrap();
    assert_eq!(cached(&d, Dependency::Variable("A")), None);
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("defined"));

    d.del_var("MISSING").unwrap();
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("${MISSING}"));
}

#[test]
fn reevaluation_replaces_the_dependency_on_a_computed_name() {
    let mut d = eval(
        r#"
A = "${${NAME}}"
NAME = "B"
B = "first"
C = "second"
"#,
    );

    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("first"));
    d.set_var("NAME", "C", true).unwrap();
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("second"));

    d.set_var("B", "previous target", true).unwrap();
    assert_eq!(
        cached(&d, Dependency::Variable("A")),
        Some(Some("second".into()))
    );
    d.set_var("C", "current target", true).unwrap();
    assert_eq!(cached(&d, Dependency::Variable("A")), None);
    assert_eq!(
        get_var!(&d, "A").unwrap().as_deref(),
        Some("current target")
    );
}

#[test]
fn flag_contents_and_variable_contents_are_invalidated_independently() {
    let mut d = eval(
        r#"
A = "value"
A[doc] = "${B}"
B = "flag"
"#,
    );
    let flag = Dependency::VarFlag("A", "doc");

    assert_eq!(
        d.get_var_flag("A", "doc", true, false).unwrap().as_deref(),
        Some("flag")
    );
    d.set_var("A", "new value", true).unwrap();
    assert_eq!(cached(&d, flag), Some(Some("flag".into())));
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("new value"));

    d.set_var("B", "new flag", true).unwrap();
    assert_eq!(cached(&d, flag), None);
    assert_eq!(
        d.get_var_flag("A", "doc", true, false).unwrap().as_deref(),
        Some("new flag")
    );
    d.del_var_flag("A", "doc");
    assert_eq!(cached(&d, flag), None);
    assert_eq!(d.get_var_flag("A", "doc", true, false).unwrap(), None);
    assert_eq!(
        cached(&d, Dependency::Variable("A")),
        Some(Some("new value".into()))
    );
}

#[test]
fn alternate_read_modes_do_not_reuse_or_replace_the_default_memo() {
    let d = eval(
        r#"
A ??= "${B}"
A:append = " extra"
B = "value"
"#,
    );

    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("value extra"));
    for (parsing, expand, no_weak_default, expected) in [
        (false, false, false, "${B} extra"),
        (true, true, false, "value"),
        (false, true, true, " extra"),
    ] {
        assert_eq!(
            d.get_var("A", parsing, expand, no_weak_default)
                .unwrap()
                .as_deref(),
            Some(expected)
        );
    }
    assert_eq!(
        cached(&d, Dependency::Variable("A")),
        Some(Some("value extra".into()))
    );
}

#[test]
fn changes_to_a_reference_inside_remove_invalidate_the_result() {
    let mut d = eval(
        r#"
A = "one two"
A:remove = "${WORD}"
WORD = "one"
"#,
    );

    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some(" two"));
    d.set_var("WORD", "two", true).unwrap();
    assert_eq!(cached(&d, Dependency::Variable("A")), None);
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("one "));
}

#[test]
fn key_expansion_invalidates_the_owner_of_a_new_deferred_operation() {
    let mut d = eval(
        r#"
TEST = "base"
TES${P} = " extra"
P = "T:append"
"#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("base"));
    assert_eq!(d.expand_keys().unwrap(), ["TES${P}"]);
    assert_eq!(cached(&d, Dependency::Variable("TEST")), None);
    assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("base extra"));
}

#[test]
fn a_recursive_cache_miss_leaves_no_result_and_can_be_retried() {
    let mut d = eval(
        r#"
A = "${B}"
B = "${A}"
"#,
    );

    let error = get_var!(&d, "A").unwrap_err();
    assert!(matches!(
        error.downcast_ref::<DataSmartError>(),
        Some(DataSmartError::RecursiveReferenceError { var }) if var == "B"
    ));
    assert_eq!(cached(&d, Dependency::Variable("A")), None);
    assert_eq!(cached(&d, Dependency::Variable("B")), None);

    d.set_var("B", "fixed", true).unwrap();
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("fixed"));
}
