use crate::{evaluate::eval, macros::get_var};

#[test]
fn reads_flags_raw_or_expanded_without_selecting_owner_overrides() {
    let d = eval(
        r#"
OVERRIDES = "b"
A[depends] = "${B}"
A:b[depends] = "variant flag"
B = "base value"
B:b = "variant value"
"#,
    );

    for (key, expand, expected) in [
        ("A", false, "${B}"),
        ("A", true, "variant value"),
        ("A:b", true, "variant flag"),
    ] {
        assert_eq!(
            d.get_var_flag(key, "depends", expand, false)
                .unwrap()
                .as_deref(),
            Some(expected)
        );
    }
    assert_eq!(get_var!(&d, "A").unwrap(), None);
}

#[test]
fn flag_only_keys_do_not_register_overrides_and_disappear_after_deletion() {
    let mut d = eval(r#"OVERRIDES = "b""#);
    d.set_var_flag("A:b", "depends", "dependency");
    d.set_var_flag("A:b", "doc", "description");

    assert_eq!(d.get_all_keys().unwrap(), ["A:b", "OVERRIDES"]);
    assert_eq!(d.get_var_flag("A", "depends", false, false).unwrap(), None);

    d.del_var_flag("A:b", "depends");
    assert_eq!(
        d.get_var_flag("A:b", "depends", false, false).unwrap(),
        None
    );
    assert_eq!(d.get_all_keys().unwrap(), ["A:b", "OVERRIDES"]);

    d.del_var_flag("A:b", "doc");
    assert_eq!(d.get_all_keys().unwrap(), ["OVERRIDES"]);
}

#[test]
fn runtime_assignment_preserves_exact_flags_and_deletes_active_variant_flags() {
    let mut d = eval(
        r#"
OVERRIDES = "b"
A[doc] = "base flag"
A:b[doc] = "variant flag"
A:b = "variant"
"#,
    );

    d.set_var("A", "runtime", false).unwrap();
    assert_eq!(
        d.get_var_flag("A", "doc", false, false).unwrap().as_deref(),
        Some("base flag")
    );
    assert_eq!(d.get_var_flag("A:b", "doc", false, false).unwrap(), None);

    d.del_var("A").unwrap();
    assert_eq!(d.get_var_flag("A", "doc", false, false).unwrap(), None);
}

#[test]
fn deleting_a_literal_operator_key_leaves_the_deferred_operation() {
    let mut d = eval(
        r#"
A = "base"
A:append = " extra"
A:append[doc] = "literal flag"
"#,
    );

    assert_eq!(d.get_all_keys().unwrap(), ["A", "A:append"]);
    d.del_var("A:append").unwrap();

    assert_eq!(
        d.get_var_flag("A:append", "doc", false, false).unwrap(),
        None
    );
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("base extra"));
}

#[test]
fn renaming_a_value_discards_source_flags_and_keeps_destination_flags() {
    let mut d = eval(
        r#"
A = "source"
A[doc] = "source flag"
DEST[doc] = "destination flag"
"#,
    );

    d.rename_var("A", "DEST").unwrap();

    assert_eq!(get_var!(&d, "DEST").unwrap().as_deref(), Some("source"));
    assert_eq!(d.get_var_flag("A", "doc", false, false).unwrap(), None);
    assert_eq!(
        d.get_var_flag("DEST", "doc", false, false)
            .unwrap()
            .as_deref(),
        Some("destination flag")
    );
}

#[test]
fn expanding_keys_applies_rename_rules_to_flags() {
    let mut d = eval(
        r#"
NAME = "name"
A_${NAME}[doc] = "flag only"
B_${NAME} = "value"
B_${NAME}[doc] = "flag and value"
"#,
    );

    d.expand_keys().unwrap();

    assert_eq!(d.get_all_keys().unwrap(), ["A_${NAME}", "B_name", "NAME"]);
    assert_eq!(
        d.get_var_flag("B_${NAME}", "doc", false, false).unwrap(),
        None
    );
    assert_eq!(d.get_var_flag("B_name", "doc", false, false).unwrap(), None);
}
