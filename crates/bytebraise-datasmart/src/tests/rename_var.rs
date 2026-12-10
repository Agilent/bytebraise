#[cfg(test)]
use crate::{evaluate::eval, macros::get_var};

#[test]
fn basic_1() {
    let mut d = eval(
        r#"
TEST = "A"
    "#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "A");

    d.rename_var("TEST", "NEW").unwrap();
    assert_eq!(get_var!(&d, "TEST").unwrap(), None);
    assert_eq!(get_var!(&d, "NEW").unwrap().unwrap(), "A");
}

#[test]
fn rename_to_append_transfers_the_raw_assignment_value_once() {
    let mut d = eval(
        r#"
X = "prefix:"
Y = "a"
Y ?= "ignored"
Y += "${TAIL}"
Y:append = "-deferred"
TAIL = "first"
"#,
    );

    assert_eq!(get_var!(&d, "X:append").unwrap(), None);
    d.rename_var("Y", "X:append").unwrap();
    assert_eq!(
        get_var!(&d, "X:append").unwrap().as_deref(),
        Some("-deferred")
    );
    assert_eq!(
        get_var!(&d, "X", expand = false).unwrap().as_deref(),
        Some("prefix:a ${TAIL}")
    );
    assert_eq!(
        get_var!(&d, "X").unwrap().as_deref(),
        Some("prefix:a first")
    );

    d.set_var("TAIL", "second", false).unwrap();
    assert_eq!(
        get_var!(&d, "X").unwrap().as_deref(),
        Some("prefix:a second")
    );
}

#[test]
fn renaming_a_weak_default_sets_explicit_destination_content() {
    let mut d = eval(r#"SOURCE ??= "fallback""#);
    d.rename_var("SOURCE", "DEST").unwrap();
    assert_eq!(
        get_var!(&d, "DEST", no_weak_default = true)
            .unwrap()
            .as_deref(),
        Some("fallback")
    );
}

#[test]
fn rename_preserves_operation_order_at_existing_destination() {
    let mut d = eval(
        r#"
OLD = "source"
OLD:append = "-source"
NEW = "destination"
NEW:append = "-destination"
    "#,
    );

    d.rename_var("OLD", "NEW").unwrap();

    assert_eq!(get_var!(&d, "OLD").unwrap(), None);
    assert_eq!(
        get_var!(&d, "NEW").unwrap().unwrap(),
        "source-destination-source"
    );
}

#[test]
fn operator_sources_are_not_renamed() {
    for old in [
        "TEST:append",
        "TEST:prepend",
        "TEST:remove",
        "TEST:a:append:b",
        "TEST:a:prepend:b",
        "TEST:a:remove:b",
    ] {
        let mut d = eval(
            r#"
TEST = "one two"
TEST:append = " three"
TEST:prepend = "zero "
TEST:remove = "two"
TEST:a = "scoped"
TEST:a:append:b = " appended"
TEST:a:prepend:b = "prepended "
TEST:a:remove:b = "scoped"
    "#,
        );

        let value = get_var!(&d, "TEST").unwrap();
        let keys = d.get_all_keys().unwrap();

        d.rename_var(old, "NEW").unwrap();

        assert_eq!(get_var!(&d, "TEST").unwrap(), value);
        assert_eq!(get_var!(&d, "NEW").unwrap(), None);
        assert_eq!(d.get_all_keys().unwrap(), keys);
    }
}

#[test]
fn rename_replaces_matching_text_and_keeps_override_registrations() {
    for (overrides, expected, keys) in [
        ("", None, vec!["OVERRIDES", "bar:bar"]),
        ("foo", Some("value"), vec!["OVERRIDES", "bar", "bar:bar"]),
        ("bar", Some("value"), vec!["OVERRIDES", "bar", "bar:bar"]),
    ] {
        let mut d = eval(format!(
            r#"
foo:foo = "value"
OVERRIDES = "{overrides}"
    "#
        ));

        d.rename_var("foo", "bar").unwrap();

        assert_eq!(d.get_all_keys().unwrap(), keys);
        assert_eq!(get_var!(&d, "bar:foo").unwrap(), None);
        assert_eq!(get_var!(&d, "bar:bar").unwrap().as_deref(), Some("value"));
        assert_eq!(get_var!(&d, "bar").unwrap().as_deref(), expected);
    }
}

#[test]
fn rename_replaces_operation_owner_and_preserves_filter() {
    for (overrides, base, variant) in [
        ("foo", " appended", Some(" appended")),
        ("bar", "base", None),
    ] {
        let mut d = eval(format!(
            r#"
foo = "base"
foo:foo:append:foo = " appended"
OVERRIDES = "{overrides}"
    "#
        ));

        d.rename_var("foo", "bar").unwrap();

        assert_eq!(
            d.get_all_keys().unwrap(),
            vec!["OVERRIDES", "bar", "bar:bar"]
        );
        assert_eq!(get_var!(&d, "bar:foo").unwrap(), None);
        assert_eq!(get_var!(&d, "bar:bar").unwrap().as_deref(), variant);
        assert_eq!(get_var!(&d, "bar").unwrap().as_deref(), Some(base));
    }
}

#[test]
fn recursive_rename_uses_the_registrations_of_each_source_key() {
    let mut d = eval(
        r#"
foo = "base"
foo:a = "parent"
foo:a:foo = "child"
OVERRIDES = "foo"
    "#,
    );

    d.rename_var("foo", "bar").unwrap();

    assert_eq!(
        d.get_all_keys().unwrap(),
        vec!["OVERRIDES", "bar", "bar:a", "bar:a:foo"]
    );
    assert_eq!(get_var!(&d, "bar").unwrap().as_deref(), Some("base"));
    assert_eq!(get_var!(&d, "bar:a").unwrap().as_deref(), Some("child"));
    assert_eq!(get_var!(&d, "bar:a:foo").unwrap().as_deref(), Some("child"));
}

#[test]
fn rename_again_keeps_the_original_selector() {
    let mut d = eval(
        r#"
foo:foo = "value"
OVERRIDES = "foo"
    "#,
    );

    d.rename_var("foo", "bar").unwrap();
    d.rename_var("bar", "BAZ").unwrap();

    assert_eq!(
        d.get_all_keys().unwrap(),
        vec!["BAZ", "BAZ:BAZ", "OVERRIDES"]
    );
    assert_eq!(get_var!(&d, "bar").unwrap(), None);
    assert_eq!(get_var!(&d, "BAZ").unwrap().as_deref(), Some("value"));
    assert_eq!(get_var!(&d, "BAZ:BAZ").unwrap().as_deref(), Some("value"));
}

#[test]
fn rename_to_operation_treats_trailing_scope_as_filter() {
    for (operator, value, inactive, active) in [
        ("append", " three", Some("one two"), Some("one two three")),
        ("prepend", "zero ", Some("one two"), Some("zero one two")),
        ("remove", "two", None, None),
    ] {
        for (overrides, expected) in [("", inactive), ("b", active)] {
            let mut d = eval(format!(
                r#"
TEST:a = "one two"
TEST:a:b = "{value}"
OVERRIDES = "{overrides}"
    "#
            ));

            d.rename_var("TEST:a", format!("WAT:{operator}")).unwrap();

            assert_eq!(get_var!(&d, "WAT").unwrap().as_deref(), expected);
            // The descendant is filtered by global OVERRIDES; a direct variant lookup
            // must not activate it by treating b as an operation scope.
            assert_eq!(get_var!(&d, "WAT:b").unwrap(), None);
        }
    }
}

#[test_log::test]
fn basic_2() {
    let mut d = eval(
        r#"
TEST:a:b:c = "1"
TEST:a:b = "2"
TEST:a = "3"
    "#,
    );

    d.rename_var("TEST:a:b", "WAT").unwrap();

    assert_eq!(get_var!(&d, "WAT").unwrap().unwrap(), "2");
    assert_eq!(get_var!(&d, "TEST:a:b:c").unwrap(), None);
    assert_eq!(get_var!(&d, "TEST:a:b").unwrap(), None);
    assert_eq!(get_var!(&d, "TEST:a").unwrap().unwrap(), "3");
    assert_eq!(get_var!(&d, "TEST").unwrap(), None);

    assert_eq!(get_var!(&d, "WAT:c").unwrap().unwrap(), "1");
}

#[test_log::test]
fn rename_to_another_scope_preserves_descendant_suffixes() {
    let mut d = eval(
        r#"
TEST:a:b:c = "1"
TEST:a:b = "2"
TEST:a = "3"
    "#,
    );

    d.rename_var("TEST:a", "WAT:t").unwrap();

    let p = d.get_all_keys().unwrap();
    assert_eq!(p, vec!["WAT:t", "WAT:t:b", "WAT:t:b:c"]);

    assert!(get_var!(&d, "TEST").unwrap().is_none());
    assert!(get_var!(&d, "TEST:a:b:c").unwrap().is_none());
    assert!(get_var!(&d, "TEST:a:b").unwrap().is_none());
    assert!(get_var!(&d, "TEST:a").unwrap().is_none());
    assert!(get_var!(&d, "WAT").unwrap().is_none());

    assert_eq!(get_var!(&d, "WAT:t:b:c").unwrap().unwrap(), "1");
    assert_eq!(get_var!(&d, "WAT:t:b").unwrap().unwrap(), "2");
    assert_eq!(get_var!(&d, "WAT:t").unwrap().unwrap(), "3");
}

#[test_log::test]
fn basic_4() {
    let mut d = eval(
        r#"
TEST:a:b:c = "1"
TEST:a:b = "2"
TEST:a = "3"
OVERRIDES = "a:b"
    "#,
    );

    d.rename_var("TEST", "WAT").unwrap();

    let p = d.get_all_keys().unwrap();
    assert_eq!(p, vec!["OVERRIDES", "WAT", "WAT:a", "WAT:a:b", "WAT:a:b:c"]);

    assert!(get_var!(&d, "TEST").unwrap().is_none());
    assert!(get_var!(&d, "TEST:a:b:c").unwrap().is_none());
    assert!(get_var!(&d, "TEST:a:b").unwrap().is_none());
    assert!(get_var!(&d, "TEST:a").unwrap().is_none());

    assert_eq!(get_var!(&d, "WAT").unwrap().unwrap(), "2");
    assert_eq!(get_var!(&d, "WAT:a:b:c").unwrap().unwrap(), "1");
    assert_eq!(get_var!(&d, "WAT:a:b").unwrap().unwrap(), "2");
    assert_eq!(get_var!(&d, "WAT:a").unwrap().unwrap(), "3");
}

#[test_log::test]
fn key_expansion_can_create_a_new_base() {
    let mut d = eval(
        r#"
TES${TT} = "WAT"
TT = "T"
    "#,
    );

    d.expand_keys().unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "WAT");
}

#[test]
fn renaming_an_assignment_can_create_an_append() {
    let mut d = eval(
        r#"
TEST:${A} = "A"
    "#,
    );

    d.rename_var("TEST:${A}", "TEST:append").unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "A");
}

#[test]
fn expanded_appends_merge_with_a_replacement_base() {
    let mut d = eval(
        r#"
TEST = "b"
TES${T} = "base"
TEST:${A} = "A"
TES${B} = "B"
TE${C}d = "C"
TE${C}d = "C"
A = "append"
B = "T:append"
C = "ST:appen"
T = "T"
    "#,
    );

    d.expand_keys().unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "baseCBA");
}

#[test_log::test]
fn expansion_can_create_an_append_without_a_base_assignment() {
    let mut d = eval(
        r#"
TEST:${A}:append = "2"
A = "a"
OVERRIDES = "a"
    "#,
    );

    d.expand_keys().unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "2");
}

#[test_log::test]
fn direct_lookup_finds_an_expanded_append_owner() {
    let mut d = eval(
        r#"
TEST:${A}:append = "2"
A = "q"
TEST:${A}:q:a:q = "P"
OVERRIDES = "a"
    "#,
    );

    d.expand_keys().unwrap();

    assert_eq!(get_var!(&d, "TEST:q").unwrap().unwrap(), "2");
}
