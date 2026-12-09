use bytebraise_datasmart::Value;
use bytebraise_datasmart::errors::DataSmartError;
use bytebraise_datasmart::evaluate::evaluate_assignments;
use bytebraise_datasmart::petgraph2::DataSmart;
use bytebraise_syntax::parser::parse_bitbake_from_str;

#[test]
fn direct_reads_preserve_typed_variables_and_exact_flags() {
    let mut data = DataSmart::new();
    data.set_var_value("ENABLED", Value::Bool(false), false)
        .unwrap();
    data.set_var_flag_value("do_compile:target", "task", Value::Integer(1));

    for expand in [false, true] {
        assert_eq!(
            data.get_var_value("ENABLED", false, expand, false).unwrap(),
            Some(Value::Bool(false))
        );
        assert_eq!(
            data.get_var_flag_value("do_compile:target", "task", expand, false)
                .unwrap(),
            Some(Value::Integer(1))
        );
    }
    assert_eq!(
        data.get_var_flag_value("do_compile", "task", true, false)
            .unwrap(),
        None
    );
    let error = data
        .get_var_flag("do_compile:target", "task", true, false)
        .unwrap_err();
    assert!(matches!(
        error.downcast_ref::<DataSmartError>(),
        Some(DataSmartError::ExpectedText { key, actual: "integer" })
            if key == "do_compile:target[task]"
    ));

    data.del_var_flag("do_compile:target", "task");
    assert_eq!(
        data.get_var_flag_value("do_compile:target", "task", true, false)
            .unwrap(),
        None
    );
}

#[test]
fn typed_overrides_follow_rename_and_deletion() {
    let mut data = DataSmart::new();
    data.set_var("SETTING", "base", true).unwrap();
    data.set_var_value("SETTING:target", Value::Integer(0), true)
        .unwrap();
    data.set_var("OVERRIDES", "target", true).unwrap();

    assert_eq!(
        data.get_var_value("SETTING", false, true, false).unwrap(),
        Some(Value::Integer(0))
    );

    data.rename_var("SETTING", "RENAMED").unwrap();
    assert_eq!(
        data.get_var_value("SETTING", false, true, false).unwrap(),
        None
    );
    assert_eq!(
        data.get_var_value("RENAMED", false, true, false).unwrap(),
        Some(Value::Integer(0))
    );

    data.del_var("RENAMED:target").unwrap();
    assert_eq!(
        data.get_var("RENAMED", false, true, false)
            .unwrap()
            .as_deref(),
        Some("base")
    );
}

#[test]
fn metadata_defaults_preserve_scalars_and_concatenation_formats_them() {
    for (initial, operator, expected) in [
        (Value::Bool(false), "+=", " suffix"),
        (Value::Integer(0), "=+", "suffix "),
        (Value::Bool(true), ".=", "Truesuffix"),
        (Value::Integer(-2), "=.", "suffix-2"),
    ] {
        let mut data = DataSmart::new();
        data.set_var_value("SETTING", initial.clone(), false)
            .unwrap();
        data.set_var_flag_value("SETTING", "flag", initial.clone());
        let defaults =
            parse_bitbake_from_str("SETTING ?= \"fallback\"\nSETTING[flag] ?= \"fallback\"");
        evaluate_assignments(&defaults, &mut data).unwrap();

        assert_eq!(
            data.get_var_value("SETTING", false, true, false).unwrap(),
            Some(initial.clone())
        );
        assert_eq!(
            data.get_var_flag_value("SETTING", "flag", true, false)
                .unwrap(),
            Some(initial)
        );

        let concatenation = parse_bitbake_from_str(&format!(
            "SETTING {operator} \"suffix\"\nSETTING[flag] {operator} \"suffix\""
        ));
        evaluate_assignments(&concatenation, &mut data).unwrap();

        assert_eq!(
            data.get_var("SETTING", false, true, false)
                .unwrap()
                .as_deref(),
            Some(expected)
        );
        assert_eq!(
            data.get_var_flag("SETTING", "flag", true, false)
                .unwrap()
                .as_deref(),
            Some(expected)
        );
    }
}

#[test]
fn varref_replacement_requires_text_only_when_there_is_a_match() {
    let mut data = DataSmart::new();
    data.set_var_value("SOURCE", Value::Bool(false), false)
        .unwrap();
    data.set_var_value("SCALAR", Value::Integer(0), false)
        .unwrap();
    data.expand_varref("SOURCE").unwrap();

    data.set_var("REFERRER", "${SOURCE}/path", false).unwrap();
    let error = data.expand_varref("SOURCE").unwrap_err();
    assert!(matches!(
        error.downcast_ref::<DataSmartError>(),
        Some(DataSmartError::ExpectedText { key, actual: "boolean" }) if key == "SOURCE"
    ));
    assert_eq!(
        data.get_var("REFERRER", false, false, false)
            .unwrap()
            .as_deref(),
        Some("${SOURCE}/path")
    );

    data.set_var("SOURCE", "base", false).unwrap();
    data.expand_varref("SOURCE").unwrap();
    assert_eq!(
        data.get_var("REFERRER", false, false, false)
            .unwrap()
            .as_deref(),
        Some("base/path")
    );
    assert_eq!(
        data.get_var_value("SCALAR", false, true, false).unwrap(),
        Some(Value::Integer(0))
    );
}

#[test]
fn deferred_concatenation_reports_type_errors_only_when_applied() {
    let mut data = DataSmart::new();
    data.set_var("TEXT", "base", true).unwrap();
    data.set_var_value("TEXT:append:target", Value::Integer(1), true)
        .unwrap();
    data.set_var_value("NUMBER", Value::Integer(2), true)
        .unwrap();
    data.set_var("NUMBER:prepend:target", "prefix", true)
        .unwrap();

    assert_eq!(
        data.get_var("TEXT", false, true, false).unwrap().as_deref(),
        Some("base")
    );
    assert_eq!(
        data.get_var_value("NUMBER", false, true, false).unwrap(),
        Some(Value::Integer(2))
    );

    data.set_var("OVERRIDES", "target", true).unwrap();
    for key in ["TEXT", "NUMBER"] {
        let error = data.get_var_value(key, false, false, false).unwrap_err();
        assert!(matches!(
            error.downcast_ref::<DataSmartError>(),
            Some(DataSmartError::ExpectedText {
                actual: "integer",
                ..
            })
        ));
    }
}

#[test]
fn deferred_removal_leaves_false_and_zero_alone() {
    let mut data = DataSmart::new();
    data.set_var("SETTING:remove", "word", true).unwrap();

    for value in [Value::Bool(false), Value::Integer(0)] {
        data.set_var_value("SETTING", value.clone(), true).unwrap();
        assert_eq!(
            data.get_var_value("SETTING", false, true, false).unwrap(),
            Some(value)
        );
    }

    data.set_var_value("SETTING", Value::Bool(true), true)
        .unwrap();
    assert_eq!(
        data.get_var_value("SETTING", false, false, false).unwrap(),
        Some(Value::Bool(true))
    );
    let error = data
        .get_var_value("SETTING", false, true, false)
        .unwrap_err();
    assert!(matches!(
        error.downcast_ref::<DataSmartError>(),
        Some(DataSmartError::ExpectedText { key, actual: "boolean" }) if key == "SETTING:remove"
    ));
}

#[test]
fn scalar_overrides_accept_false_values_and_reject_truthy_values() {
    let mut data = DataSmart::new();
    data.set_var("SETTING", "base", true).unwrap();
    data.set_var("SETTING:target", "variant", true).unwrap();

    for value in [Value::Bool(false), Value::Integer(0)] {
        data.set_var_value("OVERRIDES", value, false).unwrap();
        assert_eq!(
            data.get_var("SETTING", false, true, false)
                .unwrap()
                .as_deref(),
            Some("base")
        );
    }

    data.set_var_value("OVERRIDES", Value::Integer(1), false)
        .unwrap();
    let error = data.get_var("SETTING", false, true, false).unwrap_err();
    assert!(matches!(
        error.downcast_ref::<DataSmartError>(),
        Some(DataSmartError::ExpectedText { key, actual: "integer" }) if key == "OVERRIDES"
    ));

    data.set_var("OVERRIDES", "target", false).unwrap();
    assert_eq!(
        data.get_var("SETTING", false, true, false)
            .unwrap()
            .as_deref(),
        Some("variant")
    );
}
