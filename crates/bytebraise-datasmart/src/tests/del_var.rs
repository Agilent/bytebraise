#[cfg(test)]
use crate::{evaluate::eval, macros::get_var};

#[test]
fn deleting_a_key_keeps_its_descendants() {
    let values = [("TEST", "1"), ("TEST:a", "2"), ("TEST:a:b", "3")];
    for deleted in ["TEST", "TEST:a"] {
        let mut d = eval(
            r#"
TEST = "1"
TEST:a = "2"
TEST:a:b = "3"
"#,
        );

        for (key, value) in values {
            assert_eq!(
                get_var!(&d, key).unwrap().as_deref(),
                Some(value),
                "before deleting {deleted}: {key}"
            );
        }
        d.del_var(deleted).unwrap();

        for (key, value) in values {
            let expected = (key != deleted).then_some(value);
            assert_eq!(
                get_var!(&d, key).unwrap().as_deref(),
                expected,
                "after deleting {deleted}: {key}"
            );
        }
    }
}

#[test]
fn deleting_a_key_removes_its_deferred_operations() {
    let mut d = eval(
        r#"
TEST = "base"
TEST:append = " base-append"
TEST:b = "variant"
TEST:b:append = " variant-append"
OVERRIDES = "b"
"#,
    );

    assert_eq!(
        get_var!(&d, "TEST").unwrap().as_deref(),
        Some("variant variant-append base-append")
    );
    d.del_var("TEST:b").unwrap();
    assert_eq!(get_var!(&d, "TEST:b").unwrap(), None);
    assert_eq!(
        get_var!(&d, "TEST").unwrap().as_deref(),
        Some("base base-append")
    );

    d.del_var("TEST").unwrap();
    assert_eq!(get_var!(&d, "TEST").unwrap(), None);
}

#[test]
fn del_var_operators_1() {
    let mut d = eval(
        r#"
TEST = "1"
TEST:append = "2"
"#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "12");
    assert_eq!(get_var!(&d, "TEST:append").unwrap(), None);
    // Should have no effect
    d.del_var("TEST:append").unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "12");
}

#[test]
fn del_var_operators_2() {
    let mut d = eval(
        r#"
TEST = "1"
TEST:a = "2"
OVERRIDES = "a"
"#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "2");
    assert_eq!(get_var!(&d, "TEST:a").unwrap().unwrap(), "2");
    // Should have no effect
    d.del_var("TEST:a:append").unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "2");
}

#[test_log::test]
fn del_var_unexpanded() {
    let mut d = eval(
        r#"
TEST = "1"
TEST:${T} = "2"
"#,
    );

    d.del_var("TEST").unwrap();

    assert_eq!(get_var!(&d, "TEST").unwrap(), None);
    assert_eq!(get_var!(&d, "TEST:${T}").unwrap().unwrap(), "2");
}
