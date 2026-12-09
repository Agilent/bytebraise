#[cfg(test)]
use crate::{evaluate::eval, macros::get_var};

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

    assert_eq!(get_var!(&d, "TEST").unwrap(), " b c");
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

    assert_eq!(d.get_all_keys(), vec!["B", "TES${B}", "TEST"]);

    assert_eq!(d.expand_keys().unwrap(), vec!["TES${B}"]);
    assert_eq!(get_var!(&d, "TEST").unwrap(), "abc");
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

    assert_eq!(get_var!(&d, "TEST").unwrap(), "ac");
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

    assert_eq!(get_var!(&d, "TEST").unwrap(), "basedebc");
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
    assert_eq!(get_var!(&d, "TEST").as_deref(), Some("baseQab"));
    assert_eq!(get_var!(&d, "TEST:append:T").as_deref(), Some("b"));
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

    assert_eq!(get_var!(&d, "TEST:a").unwrap(), "3");
    assert!(get_var!(&d, "TEST:a:${C}b:c").is_none());
    assert!(get_var!(&d, "TEST:a:${C}:b").is_none());
    assert!(get_var!(&d, "TEST").is_none());

    assert_eq!(get_var!(&d, "TEST:a:p:b").unwrap(), "2");
    assert_eq!(get_var!(&d, "TEST:a:pb:c").unwrap(), "1");
}
