#[cfg(test)]
use crate::{evaluate::eval, macros::get_var};

#[test]
fn an_unresolved_scoped_key_can_be_expanded_later() {
    let key = "A:pn-${MISSING}";
    let mut d = eval(r#"A:pn-${MISSING} = "value""#);

    assert!(d.expand_keys().unwrap().is_empty());
    assert_eq!(get_var!(&d, key).unwrap().as_deref(), Some("value"));

    d.set_var("MISSING", "board", false).unwrap();
    assert_eq!(d.expand_keys().unwrap(), [key]);
    assert_eq!(get_var!(&d, key).unwrap(), None);
    assert_eq!(
        get_var!(&d, "A:pn-board").unwrap().as_deref(),
        Some("value")
    );
}

#[test]
fn expanded_assignment_replaces_an_existing_value() {
    let mut d = eval(
        r#"
TEST = "a"
TES${B} += "b"
TES${B} += "c"
B = "T"
        "#,
    );

    d.expand_keys().unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), " b c");
}

#[test]
fn expanded_append_owner_preserves_all_appends() {
    let mut d = eval(
        r#"
TEST = "a"
TES${B}:append = "b"
TES${B}:append = "c"
B = "T"
        "#,
    );

    assert_eq!(d.get_all_keys().unwrap(), vec!["B", "TES${B}", "TEST"]);

    assert_eq!(d.expand_keys().unwrap(), vec!["TES${B}"]);
    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "abc");
}

#[test]
fn repeated_assignment_that_expands_to_append_uses_the_last_value() {
    let mut d = eval(
        r#"
TEST = "a"
TES${B}ppend = "b"
TES${B}ppend = "c"
B = "T:a"
        "#,
    );

    d.expand_keys().unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "ac");
}

#[test]
fn expanded_weak_default_becomes_a_filtered_append() {
    let key = "A:append:${selector}";
    let mut d = eval(
        r#"
OVERRIDES = "a:b"
selector = "a"
A:append:${selector} ??= ""
"#,
    );

    assert_eq!(get_var!(&d, "A").unwrap(), None);
    assert_eq!(get_var!(&d, key).unwrap().as_deref(), Some(""));

    assert_eq!(d.expand_keys().unwrap(), [key]);
    assert_eq!(get_var!(&d, key).unwrap(), None);
    for expand in [false, true] {
        assert_eq!(
            get_var!(&d, "A", expand = expand).unwrap().as_deref(),
            Some("")
        );
    }

    d.set_var("OVERRIDES", "b", false).unwrap();
    assert_eq!(get_var!(&d, "A").unwrap(), None);
}

#[test]
fn expanded_keys_merge_assignments_and_appends_in_key_order() {
    let mut d = eval(
        r#"
TEST = "a"

TES${T} = "base"
TES${Y}pend = "c"
TES${X}ppend = "b"
TES${T}:append = "d"
TES${T}:append = "e"

X = "T:a"
Y = "T:ap"
T = "T"
        "#,
    );
    d.expand_keys().unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "basedebc");
}

#[test]
fn expanded_uppercase_filter_is_a_literal_key() {
    let mut d = eval(
        r#"
TEST = "base"
TES${Q}:append = "a"
TES${Q}:append = "b"
TES${Q}:append:${Q} = "b"
Q = "T"
P = "T:append"
TES${P} = "Q"
        "#,
    );
    assert_eq!(
        d.expand_keys().unwrap(),
        vec!["TES${P}", "TES${Q}", "TES${Q}:append:${Q}"]
    );
    assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("baseQab"));
    assert_eq!(get_var!(&d, "TEST:append:T").unwrap().as_deref(), Some("b"));
}

#[test_log::test]
fn expands_distinct_unresolved_components_in_scoped_keys() {
    let mut d = eval(
        r#"
        TEST:a:${C}b:c = "1"
        TEST:a:${C}:b = "2"
        TEST:a = "3"
        C = "p"
"#,
    );

    assert_eq!(
        d.expand_keys().unwrap(),
        vec!["TEST:a:${C}:b", "TEST:a:${C}b:c"]
    );

    assert_eq!(get_var!(&d, "TEST:a").unwrap().unwrap(), "3");
    assert!(get_var!(&d, "TEST:a:${C}b:c").unwrap().is_none());
    assert!(get_var!(&d, "TEST:a:${C}:b").unwrap().is_none());
    assert!(get_var!(&d, "TEST").unwrap().is_none());

    assert_eq!(get_var!(&d, "TEST:a:p:b").unwrap().unwrap(), "2");
    assert_eq!(get_var!(&d, "TEST:a:pb:c").unwrap().unwrap(), "1");
}
