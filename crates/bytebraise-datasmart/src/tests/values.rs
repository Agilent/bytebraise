#[cfg(test)]
use crate::{
    errors::DataSmartError,
    evaluate::{eval, evaluate_assignments},
    macros::get_var,
};
#[cfg(test)]
use bytebraise_syntax::parser::parse_bitbake_from_str;

#[test]
fn transitive_expansion_includes_deferred_appends() {
    let d = eval(
        r#"
A = "${B} friend!"
B = "${C}"
C = "hello"
C:append = " good"
    "#,
    );

    assert_eq!(get_var!(&d, "A").unwrap().unwrap(), "hello good friend!");
}

#[test]
fn later_assignment_preserves_deferred_append() {
    let d = eval(
        r#"
C = "hello"
C:append = " friend"
C = "see ya"
    "#,
    );

    assert_eq!(get_var!(&d, "C").unwrap().unwrap(), "see ya friend");
}

#[test]
fn runtime_assignment_clears_deferred_operations_and_active_variants() {
    let mut d = eval(
        r#"
TEST = "base"
TEST:a = "active"
TEST:b = "inactive"
TEST:append = " tail"
TEST:prepend = "head "
TEST:remove = "runtime"
OVERRIDES = "a"
        "#,
    );

    assert_eq!(
        get_var!(&d, "TEST").unwrap().as_deref(),
        Some("head active tail")
    );
    d.set_var("TEST", "runtime", false).unwrap();
    assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("runtime"));
    assert_eq!(get_var!(&d, "TEST:a").unwrap(), None);
    assert_eq!(get_var!(&d, "TEST:b").unwrap().as_deref(), Some("inactive"));

    d.set_var("OVERRIDES", "b", false).unwrap();
    assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("runtime"));
}

#[test]
fn a_default_assignment_registers_an_existing_variant_again() {
    let mut d = eval(r#"ITEM:target = "variant""#);
    d.set_var("ITEM", "base", false).unwrap();
    d.set_var("OVERRIDES", "target", false).unwrap();
    assert_eq!(get_var!(&d, "ITEM").unwrap().as_deref(), Some("base"));

    let parsed = parse_bitbake_from_str(r#"ITEM:target ?= "ignored""#);
    evaluate_assignments(&parsed, &mut d).unwrap();
    assert_eq!(get_var!(&d, "ITEM").unwrap().as_deref(), Some("variant"));
}

#[test]
fn recursive_reads_return_errors_and_leave_expansion_state_reusable() {
    let d = eval(
        r#"
DIRECT = "${DIRECT}"
FIRST = "${SECOND}"
SECOND = "${FIRST}"
VALID = "ok"
        "#,
    );

    for (key, reference) in [("DIRECT", "DIRECT"), ("FIRST", "SECOND")] {
        let error = get_var!(&d, key).unwrap_err();
        assert!(matches!(
            error.downcast_ref::<DataSmartError>(),
            Some(DataSmartError::RecursiveReferenceError { var }) if var == reference
        ));
        assert_eq!(d.expand("${VALID}").unwrap(), "ok");
    }
}

#[test]
fn recursive_overrides_return_errors_from_reads_and_key_listing() {
    let mut d = eval(
        r#"
TEST = "base"
TEST:a = "variant"
OVERRIDES = "a"
OVERRIDES:a = "${LOOP}"
LOOP = "${LOOP}"
        "#,
    );

    for error in [
        get_var!(&d, "TEST").unwrap_err(),
        d.get_all_keys().unwrap_err(),
    ] {
        assert!(matches!(
            error.downcast_ref::<DataSmartError>(),
            Some(DataSmartError::RecursiveReferenceError { var }) if var == "LOOP"
        ));
    }
    d.del_var("OVERRIDES:a").unwrap();
    assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("variant"));
}
#[test]
fn immediate_assignments_capture_current_text_and_leave_unresolved_references() {
    let d = crate::evaluate::eval(
        r#"
VALUE = "first"
VALUE := "${VALUE}/${LATER}"
LATER = "second"
"#,
    );
    assert_eq!(
        d.get_var("VALUE", false, false, false).unwrap().as_deref(),
        Some("first/${LATER}")
    );
    assert_eq!(
        d.get_var("VALUE", false, true, false).unwrap().as_deref(),
        Some("first/second")
    );
}

#[test]
fn a_failed_immediate_assignment_preserves_the_previous_value() {
    let mut d = crate::evaluate::eval(r#"VALUE = "previous""#);
    d.set_var_value("NUMBER", crate::Value::Integer(1), false)
        .unwrap();
    let root = parse_bitbake_from_str(r#"VALUE := "${NUMBER}""#);
    assert!(evaluate_assignments(&root, &mut d).is_err());
    assert_eq!(
        d.get_var("VALUE", false, false, false).unwrap().as_deref(),
        Some("previous")
    );
}
