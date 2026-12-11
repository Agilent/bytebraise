#[cfg(test)]
use crate::{evaluate::eval, macros::get_var};

#[test]
fn repeated_prepends_execute_in_declaration_order() {
    let d = eval(
        r#"
A:prepend = "first "
A:append = " tail"
A = "base"
A:prepend = "second "
"#,
    );

    assert_eq!(
        get_var!(&d, "A").unwrap().as_deref(),
        Some("second first base tail")
    );
}

#[test]
fn remove_runs_after_expansion_and_preserves_raw_reads() {
    let d = eval(
        r#"
WORDS = "one two"
EXPANDED = "${WORDS} rest"
EXPANDED:remove = "one"
LITERAL = "one two"
LITERAL:remove = "one"
        "#,
    );

    assert_eq!(
        get_var!(&d, "EXPANDED", expand = false).unwrap().as_deref(),
        Some("${WORDS} rest")
    );
    assert_eq!(
        get_var!(&d, "LITERAL", expand = false).unwrap().as_deref(),
        Some("one two")
    );
    assert_eq!(
        get_var!(&d, "EXPANDED").unwrap().as_deref(),
        Some(" two rest")
    );
    assert_eq!(get_var!(&d, "LITERAL").unwrap().as_deref(), Some(" two"));
}

#[test]
fn only_removals_that_match_the_selected_variant_apply_to_its_parent() {
    let d = eval(
        r#"
OVERRIDES = "a"
MATCH:a = "x"
MATCH:a:remove = "x"
MATCH:append = " x"
MISS:a = "base"
MISS:a:remove = "x"
MISS:append = " x"
        "#,
    );

    assert_eq!(
        get_var!(&d, "MATCH", expand = false).unwrap().as_deref(),
        Some("x x")
    );
    assert_eq!(get_var!(&d, "MATCH").unwrap().as_deref(), Some(" "));
    assert_eq!(get_var!(&d, "MISS").unwrap().as_deref(), Some("base x"));
}

#[test]
fn remove_default_1() {
    let d = eval(
        r#"
TEST = "test"
TEST:remove ?= "test"
        "#,
    );

    assert!(get_var!(&d, "TEST:remove").unwrap().is_none());
    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "");
}

#[test]
fn remove_default_2() {
    let d = eval(
        r#"
TEST = "test two three"
TEST:remove ?= "test"
TEST:remove ?= "two"
TEST:remove ?= "three"
        "#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "  ");
}

#[test]
fn remove_parts() {
    let d = eval(
        r#"
TEST = "test"
TEST:remove ?= "t"
TEST:remove ?= "est"
        "#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "test");
}

#[test]
fn remove_weak_default() {
    let d = eval(
        r#"
TEST = "test"
TEST:remove ??= "test"
        "#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "test");
    assert_eq!(
        get_var!(&d, "TEST:remove").unwrap().as_deref(),
        Some("test")
    );
}

#[test]
fn remove_dot() {
    let d = eval(
        r#"
TEST = "test three four"
TEST:remove ??= "test"

TEST:remove .= "four"
TEST:remove =. "three"
        "#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "test  ");
}

#[test]
fn remove_plus() {
    // In BitBake, this would be like adding ' test', ' four', and 'three ' to remove.
    // But since 'remove' is whitespace delimited, it is equivalent to just using =.
    let d = eval(
        r#"
TEST = "test three four"
TEST:remove += "test"
TEST:remove += "four"
TEST:remove =+ "three"
        "#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "  ");
}

#[test]
fn plus_equals() {
    let d = eval(
        r#"
TEST = "base"
TEST:append += "test"
TEST:prepend += "four"
        "#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), " fourbase test");
}

#[test]
fn equals_plus() {
    let d = eval(
        r#"
TEST = "base"
TEST:append =+ "test"
TEST:prepend =+ "four"
        "#,
    );

    assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "four basetest ");
}
