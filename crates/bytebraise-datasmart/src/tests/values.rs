#[cfg(test)]
use crate::{evaluate::eval, macros::get_var};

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

    assert_eq!(get_var!(&d, "A").unwrap(), "hello good friend!");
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

    assert_eq!(get_var!(&d, "C").unwrap(), "see ya friend");
}
