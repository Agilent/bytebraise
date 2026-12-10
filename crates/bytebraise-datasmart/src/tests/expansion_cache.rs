use super::{DataSmart, Dependency};
use crate::Value;
use crate::expansion_cache::CacheEntry::{self, Cached, Uncached};
use crate::variable_parser::ExactKey;
use crate::{errors::DataSmartError, evaluate::eval, macros::get_var};

#[test]
fn snapshots_copy_declarations_with_independent_caches_and_mutations() {
    let mut source = eval(
        r#"
MODE = "target"
OVERRIDES = "${MODE}"
ITEM = "base"
ITEM:target = "variant"
ITEM[flag] = "${ITEM}"
"#,
    );
    let item = Dependency::Variable(ExactKey::new("ITEM"));
    assert_eq!(
        get_var!(&source, "ITEM").unwrap().as_deref(),
        Some("variant")
    );
    assert!(matches!(cached(&source, item), Cached(_)));

    let mut copy = source.snapshot();
    assert_eq!(cached(&copy, item), Uncached);
    assert!(copy.state.active_overrides.borrow().is_none());
    assert_eq!(
        copy.get_var_flag("ITEM", "flag", true, false)
            .unwrap()
            .as_deref(),
        Some("variant")
    );

    copy.set_var("MODE", "", false).unwrap();
    assert_eq!(get_var!(&copy, "ITEM").unwrap().as_deref(), Some("base"));
    assert_eq!(
        get_var!(&source, "ITEM").unwrap().as_deref(),
        Some("variant")
    );

    source.del_var("ITEM").unwrap();
    assert_eq!(
        source.get_var_flag("ITEM", "flag", false, false).unwrap(),
        None
    );
    assert_eq!(
        copy.get_var_flag("ITEM", "flag", true, false)
            .unwrap()
            .as_deref(),
        Some("base")
    );
}

#[cfg(feature = "python")]
#[test]
fn python_values_and_overrides_are_recomputed_without_dropping_unrelated_memos() {
    use pyo3::prelude::*;

    fn set_mode(mode: Option<&str>) {
        Python::attach(|py| {
            let sys = py.import("sys").unwrap();
            if let Some(mode) = mode {
                sys.setattr("_bytebraise_cache_test_mode", mode).unwrap();
            } else {
                sys.delattr("_bytebraise_cache_test_mode").unwrap();
            }
        });
    }

    set_mode(Some("target"));
    let data = eval(
        r#"
MODE = "${@sys._bytebraise_cache_test_mode}"
OVERRIDES = "${MODE}"
ITEM = "base"
ITEM:target = "variant"
REF = "${ITEM}:${MODE}"
STABLE = "retained"
"#,
    );
    assert_eq!(
        get_var!(&data, "REF").unwrap().as_deref(),
        Some("variant:target")
    );
    assert_eq!(
        get_var!(&data, "STABLE").unwrap().as_deref(),
        Some("retained")
    );
    for key in ["MODE", "OVERRIDES", "ITEM", "REF"] {
        assert_eq!(
            cached(&data, Dependency::Variable(ExactKey::new(key))),
            Uncached
        );
    }
    assert!(data.state.active_overrides.borrow().is_none());

    set_mode(Some(""));
    assert_eq!(get_var!(&data, "REF").unwrap().as_deref(), Some("base:"));
    assert_eq!(
        cached(&data, Dependency::Variable(ExactKey::new("STABLE"))),
        Cached(Some("retained".into()))
    );
    set_mode(None);
}

#[test]
fn a_dependency_can_change_between_text_and_a_scalar() {
    let mut d = eval(
        r#"
SOURCE = "first"
REFERRER = "${SOURCE}"
"#,
    );
    let referrer = Dependency::Variable(ExactKey::new("REFERRER"));

    assert_eq!(get_var!(&d, "REFERRER").unwrap().as_deref(), Some("first"));
    assert_eq!(cached(&d, referrer), Cached(Some("first".into())));

    d.set_var_value("SOURCE", Value::Integer(1), false).unwrap();
    assert_eq!(cached(&d, referrer), Uncached);
    let error = get_var!(&d, "REFERRER").unwrap_err();
    assert!(matches!(
        error.downcast_ref::<DataSmartError>(),
        Some(DataSmartError::ExpectedText { key, actual: "integer" }) if key == "SOURCE"
    ));
    assert_eq!(cached(&d, referrer), Uncached);
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("SOURCE"))),
        Cached(Some(Value::Integer(1)))
    );

    d.set_var("SOURCE", "second", false).unwrap();
    assert_eq!(get_var!(&d, "REFERRER").unwrap().as_deref(), Some("second"));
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
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Cached(Some("first".into()))
    );
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("first"));

    d.set_var("C", "second", true).unwrap();
    for name in ["A", "B", "C"] {
        assert_eq!(
            cached(&d, Dependency::Variable(ExactKey::new(name))),
            Uncached
        );
    }
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("second"));
}

#[test]
fn defining_a_missing_variable_invalidates_its_cached_dependents() {
    let mut d = eval(r#"A = "${MISSING}""#);
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("${MISSING}"));
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("MISSING"))),
        Cached(None)
    );

    d.set_var("MISSING", "defined", true).unwrap();
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Uncached
    );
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
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Cached(Some("second".into()))
    );
    d.set_var("C", "current target", true).unwrap();
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Uncached
    );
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
    let flag = Dependency::VarFlag(ExactKey::new("A"), "doc");

    assert_eq!(
        d.get_var_flag("A", "doc", true, false).unwrap().as_deref(),
        Some("flag")
    );
    d.set_var("A", "new value", true).unwrap();
    assert_eq!(cached(&d, flag), Cached(Some("flag".into())));
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("new value"));

    d.set_var("B", "new flag", true).unwrap();
    assert_eq!(cached(&d, flag), Uncached);
    assert_eq!(
        d.get_var_flag("A", "doc", true, false).unwrap().as_deref(),
        Some("new flag")
    );
    d.del_var_flag("A", "doc");
    assert_eq!(cached(&d, flag), Uncached);
    assert_eq!(d.get_var_flag("A", "doc", true, false).unwrap(), None);
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Cached(Some("new value".into()))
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
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Cached(Some("value extra".into()))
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
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Uncached
    );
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
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("TEST"))),
        Uncached
    );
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
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Uncached
    );
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("B"))),
        Uncached
    );

    d.set_var("B", "fixed", true).unwrap();
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("fixed"));
}

#[test]
fn adding_updating_and_deleting_an_override_invalidates_its_owner() {
    let mut d = eval(
        r#"
OVERRIDES = "b"
A = "base"
"#,
    );

    d.get_all_keys().unwrap();
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("base"));

    for (assigned, expected) in [("variant", "variant"), ("updated", "updated")] {
        d.set_var("A:b", assigned, true).unwrap();
        assert!(d.state.active_overrides.borrow().is_some());
        assert_eq!(
            cached(&d, Dependency::Variable(ExactKey::new("A"))),
            Uncached
        );
        assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some(expected));
    }

    d.del_var("A:b").unwrap();
    assert!(d.state.active_overrides.borrow().is_some());
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Uncached
    );
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("base"));
}

#[test]
fn only_relevant_writes_invalidate_filtered_operations_and_active_overrides() {
    let mut d = eval(
        r#"
OVERRIDES = "${MODE}"
MODE = ""
A = "base"
A:append:b = " extra"
LITERAL = "plain"
"#,
    );

    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("base"));
    assert_eq!(get_var!(&d, "LITERAL").unwrap().as_deref(), Some("plain"));
    d.set_var("UNRELATED", "other", true).unwrap();

    assert!(d.state.active_overrides.borrow().is_some());
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Cached(Some("base".into()))
    );

    d.set_var("MODE", "b", true).unwrap();
    assert!(d.state.active_overrides.borrow().is_none());
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Uncached
    );
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("LITERAL"))),
        Cached(Some("plain".into()))
    );
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("base extra"));
}

#[test]
fn override_convergence_respects_precedence_order() {
    let d = eval(
        r#"
OVERRIDES = "a:b"
OVERRIDES:b = "b:a"
X:a = "A"
X:b = "B"
"#,
    );

    assert_eq!(get_var!(&d, "X").unwrap().as_deref(), Some("A"));
}

#[test]
fn oscillating_overrides_can_be_corrected_after_a_failed_lookup() {
    let mut d = eval(
        r#"
OVERRIDES = "a"
OVERRIDES:a = "b"
X:a = "A"
"#,
    );

    let error = get_var!(&d, "X").unwrap_err();
    assert!(error.to_string().contains("OVERRIDES did not stabilize"));
    assert!(d.state.active_overrides.borrow().is_none());

    d.set_var("OVERRIDES:a", "a", true).unwrap();
    assert_eq!(get_var!(&d, "X").unwrap().as_deref(), Some("A"));
}

#[test]
fn override_invalidation_includes_inputs_used_only_in_the_first_pass() {
    let mut d = eval(
        r#"
OVERRIDES = "${MODE}"
OVERRIDES:b = "${HELD}"
MODE = "b"
HELD = "b"
X = "base"
X:b = "variant"
"#,
    );

    assert_eq!(get_var!(&d, "X").unwrap().as_deref(), Some("variant"));
    d.set_var("MODE", "", true).unwrap();

    assert!(d.state.active_overrides.borrow().is_none());
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("X"))),
        Uncached
    );
    assert_eq!(get_var!(&d, "X").unwrap().as_deref(), Some("base"));
}

#[test]
fn a_nested_lookup_can_compute_overrides_without_caching_provisional_values() {
    let mut d = eval(
        r#"
OUT = "${A}"
OVERRIDES = "${A}"
A = "b"
A:b = "b:c"
"#,
    );

    assert_eq!(get_var!(&d, "OUT").unwrap().as_deref(), Some("b:c"));
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("A"))),
        Cached(Some("b:c".into()))
    );
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("OVERRIDES"))),
        Uncached
    );

    // A and the active override set depend on each other.
    d.set_var("A", "", true).unwrap();
    assert!(d.state.active_overrides.borrow().is_none());
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("OUT"))),
        Uncached
    );
    assert_eq!(get_var!(&d, "OUT").unwrap().as_deref(), Some(""));
}

#[test]
fn unrelated_reads_remain_available_after_a_failed_override_calculation() {
    let mut d = eval(
        r#"
OVERRIDES = "b"
OVERRIDES:b = "${LOOP}"
LOOP = "${LOOP}"
A:b = "variant"
LITERAL = "plain"
"#,
    );

    assert!(get_var!(&d, "A").is_err());
    assert!(d.get_all_keys().is_err());
    assert!(d.state.active_overrides.borrow().is_none());
    assert_eq!(get_var!(&d, "LITERAL").unwrap().as_deref(), Some("plain"));

    d.set_var("LOOP", "b", true).unwrap();
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("variant"));
}

#[test]
fn renaming_an_override_input_invalidates_source_and_destination_lookups() {
    let mut d = eval(
        r#"
OVERRIDES = "${MODE}"
MODE = "b"
A = "base"
A:b = "variant"
"#,
    );

    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("variant"));
    assert_eq!(get_var!(&d, "NEW_MODE").unwrap(), None);
    d.rename_var("MODE", "NEW_MODE").unwrap();

    assert!(d.state.active_overrides.borrow().is_none());
    assert_eq!(
        cached(&d, Dependency::Variable(ExactKey::new("NEW_MODE"))),
        Uncached
    );
    assert_eq!(get_var!(&d, "NEW_MODE").unwrap().as_deref(), Some("b"));
    assert_eq!(get_var!(&d, "MODE").unwrap(), None);
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("base"));
}

fn cached(data: &DataSmart, key: Dependency<'_>) -> CacheEntry {
    let cache = data.state.expansion_cache.borrow();
    cache
        .index(key)
        .map_or(Uncached, |node| cache.entry(node).clone())
}
