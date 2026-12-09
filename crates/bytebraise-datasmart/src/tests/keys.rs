#[cfg(test)]
use crate::evaluate::eval;

#[test]
fn basic_keys_1() {
    let d = eval(
        r#"
TEST:${B} = "WAT"
"#,
    );

    let keys = d.get_all_keys().unwrap();
    assert_eq!(keys, vec!["TEST:${B}"]);
}

#[test]
fn listed_parents_depend_on_active_override_suffixes() {
    let declarations = r#"
B:c:d = "test"
B:c:${Q} = "test"
"#;

    // The unexpanded ${Q} stays in the key because it starts with '$'.
    for (overrides, expected) in [
        ("", vec!["B:c:${Q}", "B:c:d"]),
        (
            r#"OVERRIDES = "c:d""#,
            vec!["B", "B:c", "B:c:${Q}", "B:c:d", "OVERRIDES"],
        ),
        (
            r#"OVERRIDES = "d""#,
            vec!["B:c", "B:c:${Q}", "B:c:d", "OVERRIDES"],
        ),
        (r#"OVERRIDES = "c""#, vec!["B:c:${Q}", "B:c:d", "OVERRIDES"]),
        (
            r#"OVERRIDES = "${Q}""#,
            vec!["B:c:${Q}", "B:c:d", "OVERRIDES"],
        ),
        (
            r#"OVERRIDES = "c:${Q}""#,
            vec!["B:c:${Q}", "B:c:d", "OVERRIDES"],
        ),
    ] {
        let d = eval(format!("{declarations}\n{overrides}"));
        assert_eq!(d.get_all_keys().unwrap(), expected, "{overrides}");
    }
}

#[test]
fn unexpanded_component_separates_override_namespaces() {
    let d = eval(
        r#"
B:c:d = "test"
B:c:${Q}:p:d = "test"
OVERRIDES = "d"
"#,
    );

    let keys = d.get_all_keys().unwrap();
    assert_eq!(
        keys,
        vec!["B:c", "B:c:${Q}:p", "B:c:${Q}:p:d", "B:c:d", "OVERRIDES"]
    );
}

#[test]
fn operators_1() {
    let d = eval(
        r#"
B:append = "A"
B = "Q"
B:append:q = "T"
"#,
    );

    let keys = d.get_all_keys().unwrap();
    assert_eq!(keys, vec!["B"]);
}

#[test]
fn operators_2() {
    let d = eval(
        r#"
B = "A"
B:a = "Q"
B:a:b:append = "T"
"#,
    );

    let keys = d.get_all_keys().unwrap();
    assert_eq!(keys, vec!["B", "B:a", "B:a:b"]);
}

#[test]
fn operators_3() {
    let d = eval(
        r#"
B = "A"
B:a:${Q}:append = "Q"
"#,
    );

    let keys = d.get_all_keys().unwrap();
    assert_eq!(keys, vec!["B", "B:a:${Q}"]);
}

#[test]
fn operators_4() {
    let d = eval(
        r#"
B = "A"
B:a:${Q}:append = "Q"
B:a:${Q}:append:t = "T"
B:a:${Q}:t:g:b:append:t:p = "D"
OVERRIDES = "b"
"#,
    );

    let keys = d.get_all_keys().unwrap();
    assert_eq!(
        keys,
        vec![
            "B",
            "B:a:${Q}",
            "B:a:${Q}:t:g",
            "B:a:${Q}:t:g:b",
            "OVERRIDES"
        ]
    );

    let d = eval(
        r#"
B = "A"
B:a:${Q}:append = "Q"
B:a:${Q}:append:t = "T"
B:a:${Q}:t:g:b:append:t:p = "D"
OVERRIDES = "b:g"
"#,
    );

    let keys = d.get_all_keys().unwrap();
    assert_eq!(
        keys,
        vec![
            "B",
            "B:a:${Q}",
            "B:a:${Q}:t",
            "B:a:${Q}:t:g",
            "B:a:${Q}:t:g:b",
            "OVERRIDES"
        ]
    );
}
