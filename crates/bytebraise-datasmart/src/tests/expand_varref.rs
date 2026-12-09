use crate::{
    evaluate::{eval, evaluate_assignments},
    macros::get_var,
    petgraph2::DataSmart,
};
use bytebraise_syntax::parser::parse_bitbake_from_str;

#[test]
fn layer_paths_are_frozen_before_loading_the_next_layer() {
    let mut d = DataSmart::new();
    let layer_conf = parse_bitbake_from_str(
        r#"
BBFILES += "${LAYERDIR}/recipes/*.bb"
BBFILE_PATTERNS += "^${LAYERDIR_RE}/"
"#,
    );

    for path in ["/layers/core", "/layers/tools+"] {
        d.set_var("LAYERDIR", path, false).unwrap();
        d.set_var("LAYERDIR_RE", regex::escape(path), false)
            .unwrap();
        evaluate_assignments(&layer_conf, &mut d).unwrap();

        d.expand_varref("LAYERDIR").unwrap();
        d.expand_varref("LAYERDIR_RE").unwrap();
    }
    d.del_var("LAYERDIR").unwrap();
    d.del_var("LAYERDIR_RE").unwrap();

    assert_eq!(
        get_var!(&d, "BBFILES").unwrap().as_deref(),
        Some(" /layers/core/recipes/*.bb /layers/tools+/recipes/*.bb")
    );
    assert_eq!(
        get_var!(&d, "BBFILE_PATTERNS").unwrap().as_deref(),
        Some(r" ^/layers/core/ ^/layers/tools\+/")
    );
}

#[test]
fn substitutes_the_raw_value_in_variable_contents() {
    let mut d = eval(
        r#"
ROOT = "/layers"
LAYERDIR = "${ROOT}/core"
BEFORE = "${LAYERDIR}/${NAME} ${LAYERDIR}"
SEPARATE = "${LAYERDIR_SUFFIX}"
A[doc] = "${LAYERDIR}"
"#,
    );
    d.rename_var("BEFORE", "AFTER").unwrap();
    d.expand_varref("LAYERDIR").unwrap();

    assert_eq!(
        get_var!(&d, "AFTER", expand = false).unwrap().as_deref(),
        Some("${ROOT}/core/${NAME} ${ROOT}/core")
    );
    assert_eq!(
        get_var!(&d, "SEPARATE", expand = false).unwrap().as_deref(),
        Some("${LAYERDIR_SUFFIX}")
    );
    assert_eq!(
        d.get_var_flag("A", "doc", false, false).unwrap().as_deref(),
        Some("${LAYERDIR}")
    );
}

#[test]
fn rewrites_keys_in_insertion_order() {
    for (declarations, expected_base, expected_variant) in [
        (
            r#"
A = "first value"
A:b = "${LAYERDIR}/variant"
A = "${LAYERDIR}/base"
"#,
            Some("/layer/variant"),
            None,
        ),
        (
            r#"
A:b = "${LAYERDIR}/variant"
A = "${LAYERDIR}/base"
"#,
            Some("/layer/base"),
            Some("/layer/variant"),
        ),
        (
            r#"A:b = "${LAYERDIR}/variant""#,
            None,
            Some("/layer/variant"),
        ),
        (
            r#"
A[doc] = "flag-only owner"
A:b = "${LAYERDIR}/variant"
"#,
            Some("/layer/variant"),
            None,
        ),
    ] {
        let mut d = eval(format!(
            "OVERRIDES = \"b\"\nLAYERDIR = \"/layer\"\n{declarations}"
        ));
        d.expand_varref("LAYERDIR").unwrap();
        d.set_var("OVERRIDES", "", false).unwrap();

        assert_eq!(get_var!(&d, "A").unwrap().as_deref(), expected_base);
        assert_eq!(get_var!(&d, "A:b").unwrap().as_deref(), expected_variant);
    }
}

#[test]
fn replacement_is_a_runtime_assignment() {
    let mut d = eval(
        r#"
LAYERDIR = "/layer"
A = "drop"
A:append = " ${LAYERDIR}/tail"
A:remove = "drop"
"#,
    );

    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some(" /layer/tail"));
    d.expand_varref("LAYERDIR").unwrap();
    d.del_var("LAYERDIR").unwrap();

    assert_eq!(
        get_var!(&d, "A").unwrap().as_deref(),
        Some("drop /layer/tail")
    );
}

#[test]
fn an_unset_source_is_an_error_only_when_referenced() {
    let mut d = DataSmart::new();
    d.expand_varref("UNSET").unwrap();

    d.set_var("A", "${UNSET}", true).unwrap();
    assert!(d.expand_varref("UNSET").is_err());
    assert_eq!(get_var!(&d, "A").unwrap().as_deref(), Some("${UNSET}"));
}
