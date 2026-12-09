use bytebraise_datasmart::petgraph2::DataSmart;

#[cfg(not(feature = "python"))]
#[test]
fn inline_python_is_reported_only_when_expanded() {
    let mut data = DataSmart::new();
    data.set_var("A", "${@1+2}", false).unwrap();
    assert_eq!(
        data.get_var("A", false, false, false).unwrap().as_deref(),
        Some("${@1+2}")
    );
    assert!(
        data.get_var("A", false, true, false)
            .unwrap_err()
            .to_string()
            .contains("built without Python support")
    );
}

#[cfg(feature = "python")]
mod enabled {
    use super::DataSmart;
    use bytebraise_datasmart::Value;
    use bytebraise_datasmart::errors::DataSmartError;
    use bytebraise_datasmart::evaluate::eval;
    use bytebraise_datasmart::python::compile_function;
    use pyo3::exceptions::{PyRuntimeError, PyValueError};
    use pyo3::{PyErr, Python};

    #[test]
    fn python_and_variable_references_expand_together() {
        let data = eval(
            r#"
foo = "ready"
bar = "${unsetvar}"
"#,
        );
        assert_eq!(data.expand("${@5*12}").unwrap(), "60");
        assert_eq!(data.expand("${${@'foo'}}").unwrap(), "ready");
        assert_eq!(
            data.expand("${@d.getVar('foo') + ':' + '${foo}'}").unwrap(),
            "ready:ready"
        );
        assert_eq!(
            data.expand("${@d.getVar('foo') + ' ${bar}'}").unwrap(),
            "${@d.getVar('foo') + ' ${unsetvar}'}"
        );
    }

    #[test]
    fn python_accessors_read_the_live_store_and_convert_scalars() {
        let mut data = eval(
            r#"
OVERRIDES = "target"
SETTING = "base"
SETTING:target = "active"
SETTING[note] = "${SETTING} text"
SETTING[weak] ??= "fallback"
SETTING[_internal] = "private"
"#,
        );
        data.set_var_value("ENABLED", Value::Bool(false), false)
            .unwrap();
        data.set_var_flag_value("SETTING", "task", Value::Integer(1));

        for expression in [
            "d.getVar('ENABLED') is False",
            "d.getVar('missing') is None",
            "d.getVarFlag('SETTING', 'task') == 1",
            "d.getVarFlag('SETTING', '_content') == 'active'",
            "d.getVarFlag('SETTING', '_content', parsing=True) == 'base'",
            "d.getVarFlags('SETTING', ['note'])['note'] == 'active text'",
            "d.getVarFlags('SETTING')['weak'] == 'fallback'",
            "'_internal' not in d.getVarFlags('SETTING')",
            "d.getVarFlags('SETTING', internalflags=True)['_content'] == 'base'",
            "d.getVarFlags('SETTING', internalflags=True)['_internal'] == 'private'",
            "d.expand('${SETTING}') == 'active'",
            "bb.utils.contains('SETTING', 'active', 'yes', 'no', d) == 'yes'",
            "bb.parse.vars_from_file('example_1.2.bb', d)[1] == '1.2'",
        ] {
            assert_eq!(
                data.expand(format!("${{@{expression}}}")).unwrap(),
                "True",
                "{expression}"
            );
        }
    }

    #[test]
    fn python_methods_and_failures_keep_their_behavior() {
        compile_function(
            "_bytebraise_expansion_test_function",
            "def _bytebraise_expansion_test_function(d):\n    return d.getVar('VALUE')\n",
        )
        .unwrap();
        let mut data = DataSmart::new();
        data.set_var("VALUE", "current", false).unwrap();
        assert_eq!(
            data.expand("${@_bytebraise_expansion_test_function(d)}")
                .unwrap(),
            "current"
        );

        let syntax = data.expand("${@foo = 5}").unwrap_err();
        assert!(
            syntax
                .downcast_ref::<DataSmartError>()
                .is_some_and(|error| { matches!(error, DataSmartError::PythonSyntaxError { .. }) })
        );

        data.set_var("FAIL", "${@int('invalid')}", false).unwrap();
        let runtime = data
            .expand("${FAIL}")
            .unwrap_err()
            .downcast::<PyErr>()
            .unwrap();
        Python::with_gil(|py| assert!(runtime.is_instance_of::<PyValueError>(py)));
    }

    #[test]
    fn recursive_python_reads_fail_and_raw_reads_are_allowed() {
        let mut data = DataSmart::new();
        data.set_var("VALUE", "${@d.getVar('VALUE')}", false)
            .unwrap();
        let error = data.get_var("VALUE", false, true, false).unwrap_err();
        assert!(format!("{error:#}").contains("variable references itself"));

        data.set_var_flag("VALUE", "note", "${@d.getVarFlag('VALUE', 'note')}");
        let error = data.get_var_flag("VALUE", "note", true, false).unwrap_err();
        assert!(format!("{error:#}").contains("variable references itself"));

        data.set_var("VALUE", "${@bool(d.getVar('VALUE', False))}", false)
            .unwrap();
        assert_eq!(
            data.get_var("VALUE", false, true, false)
                .unwrap()
                .as_deref(),
            Some("True")
        );
    }

    #[test]
    fn python_views_expire_even_when_python_keeps_a_reference() {
        let mut data = DataSmart::new();
        data.set_var("VALUE", "before", false).unwrap();
        data.expand("${@setattr(sys, '_bytebraise_saved_view', d)}")
            .unwrap();
        data.set_var("VALUE", "after", false).unwrap();
        let error = data
            .expand("${@sys._bytebraise_saved_view.getVar('VALUE')}")
            .unwrap_err()
            .downcast::<PyErr>()
            .unwrap();
        Python::with_gil(|py| {
            assert!(error.is_instance_of::<PyRuntimeError>(py));
            assert!(error.to_string().contains("outside its expansion"));
            py.import("sys")
                .unwrap()
                .delattr("_bytebraise_saved_view")
                .unwrap();
        });
    }
}
