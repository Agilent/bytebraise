mod del_var;
mod expand_keys;
#[cfg(test)]
mod expand_varref;
mod keys;
mod mixed_operators;
mod quirks;
mod rename_var;
mod values;
#[cfg(test)]
mod varflags;

#[cfg(test)]
mod test {
    use crate::evaluate::eval;
    use crate::macros::get_var;
    use crate::petgraph2::DataSmart;

    #[test]
    fn doc_examples() {
        let d = eval(
            r#"
A = "1"
A:append = "2"
A:append = "3"
A += "4"
A .= "5"
        "#,
        );

        assert_eq!(get_var!(&d, "A").unwrap().unwrap(), "1 4523");
    }

    #[test]
    fn none() {
        let d = DataSmart::new();
        assert_eq!(get_var!(&d, "NOT_EXIST").unwrap(), None);
    }

    #[test]
    fn parsing_mode_excludes_deferred_operations() {
        let d = eval(
            r#"
FIRST = "one"
TEST = "${FIRST} two"
TEST:append = " three"
TEST:prepend = "zero "
TEST:remove = "two"
        "#,
        );

        // BitBake's assignment parser reads the unexpanded value with weak defaults disabled.
        assert_eq!(
            get_var!(
                &d,
                "TEST",
                expand = false,
                no_weak_default = true,
                parsing = true
            )
            .unwrap(),
            Some("${FIRST} two".into())
        );
        assert_eq!(
            get_var!(&d, "TEST").unwrap(),
            Some("zero one  three".into())
        );
    }

    #[test]
    fn selects_the_most_specific_active_override() {
        let variants = r#"
TEST = "1"
TEST:more = "2"
TEST:more:specific = "3"
        "#;

        for (overrides, expected) in [
            ("", "1"),
            ("OVERRIDES = \"\"", "1"),
            ("OVERRIDES = \"more\"", "2"),
            ("OVERRIDES = \"more:specific\"", "3"),
        ] {
            let d = eval(format!("{variants}\n{overrides}"));
            assert_eq!(
                get_var!(&d, "TEST").unwrap().as_deref(),
                Some(expected),
                "{overrides}"
            );
        }
    }

    #[test]
    fn changing_overrides_refreshes_a_previous_lookup() {
        let mut d = eval(
            r#"
TEST = "base"
TEST:a = "first"
TEST:b = "second"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("base"));
        d.set_var("OVERRIDES", "a", true).unwrap();
        assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("first"));
        d.set_var("OVERRIDES", "b", true).unwrap();
        assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("second"));
        d.del_var("OVERRIDES").unwrap();
        assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("base"));
    }

    #[test]
    fn changing_an_override_dependency_refreshes_a_previous_lookup() {
        let mut d = eval(
            r#"
TEST = "base"
TEST:a = "first"
TEST:b = "second"
MACHINE = "a"
OVERRIDES = "${MACHINE}"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("first"));
        d.set_var("MACHINE", "b", true).unwrap();
        assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("second"));
        d.rename_var("MACHINE", "SAVED_MACHINE").unwrap();
        assert_eq!(get_var!(&d, "TEST").unwrap().as_deref(), Some("base"));
    }

    #[test]
    fn selected_descendant_excludes_ancestor_append() {
        let d = eval(
            r#"
TEST = "1"
TEST:more:append = "2"
TEST:more:specific = "3"
TEST:more:specific = "4"
OVERRIDES = "more:specific"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("4".into()));
    }

    #[test]
    fn last_assignment_wins_in_selected_scope() {
        let d = eval(
            r#"
TEST = "1"
TEST:more = "2"
TEST:more:specific = "3"
TEST:more:specific = "4"
TEST:more = "5"
TEST:more = "6"
OVERRIDES = "more"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("6".into()));
    }

    #[test]
    fn last_assignment_keeps_ordered_unfiltered_appends() {
        let d = eval(
            r#"
TEST = "1"
TEST = "2"
TEST:append = "3"
TEST:append = "4"
TEST:append:a = "NO"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("234".into()));
    }

    #[test]
    fn scoped_append_can_supply_a_variant_without_an_assignment() {
        let d = eval(
            r#"
TEST = "1"
TEST = "2"
TEST:append = "3"
TEST:append = "4"
TEST:b:append = "BASE"
OVERRIDES = "b"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("BASE34".into()));
    }

    #[test]
    fn selected_variant_applies_its_own_prepend_and_append() {
        let d = eval(
            r#"
TEST = "1"
TEST = "2"
TEST:append = "3"
TEST:append = "4"
TEST:b:append = "BASE"
TEST:b = "OH YES"
TEST:c:prepend = "Q"
TEST:c = "WHAT"
TEST:c:append = "!"
OVERRIDES = "b:c"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("QWHAT!34".into()));
    }

    #[test]
    fn expanded_scoped_append_precedes_unqualified_append() {
        let mut d = eval(
            r#"
TEST:append = "why?"
TEST:a:b:append = "first"
TEST:a:b:${OP} = "OP"
OP = "append"
OVERRIDES = "a:b"
            "#,
        );

        d.expand_keys().unwrap();

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("firstOPwhy?".into()));
    }

    #[test]
    fn override_with_trailing_colon() {
        let d = eval(
            r#"
TEST = "1"
TEST:b = "2"
TEST:c = "3"
OVERRIDES = "b:c:"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("3".into()));
    }

    #[test]
    fn override_priority_is_independent_of_declaration_order() {
        for declarations in [
            "TEST:b:a = \"6\"\nTEST:a:b = \"5\"",
            "TEST:a:b = \"5\"\nTEST:b:a = \"6\"",
        ] {
            let d = eval(format!(
                r#"
TEST = "1"
TEST:a = "2"
TEST:b = "3"
{declarations}
OVERRIDES = "a:b:c"
            "#
            ));

            assert_eq!(
                get_var!(&d, "TEST").unwrap().as_deref(),
                Some("5"),
                "{declarations}"
            );
        }
    }

    #[test]
    fn priority_across_permutations_of_three_overrides() {
        let d = eval(
            r#"
TEST = "1"
TEST:c:b:a = "2"
TEST:a:b:c = "3"
TEST:c:a:b = "4"
TEST:b:a:c = "5"
TEST:b:c:a = "6"
OVERRIDES = "a:b:c"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("3".into()));
    }

    #[test]
    fn repeated_override_can_select_a_deeper_key() {
        let d = eval(
            r#"
TEST = "1"
TEST:a = "2"
TEST:a:a = "3"
OVERRIDES = "a:b:c"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("3".into()));
    }

    #[test]
    fn override_selection_prefers_a_later_collapse_pass() {
        let d = eval(
            r#"
TEST:b = "b"
TEST:a:a = "a:a"
OVERRIDES = "a:b"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("a:a".into()));
    }

    #[test]
    fn override_lookup_resolves_selected_variants_recursively() {
        let d = eval(
            r#"
TEST:a:a:a = "first"
TEST:a:a = "second"
OVERRIDES = "a"
            "#,
        );
        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("first".into()));

        let d = eval(
            r#"
TEST:a:a = "first"
TEST:a:a:a = "second"
OVERRIDES = "a"
            "#,
        );
        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("second".into()));

        let d = eval(
            r#"
TEST:a:a:a = "first"
TEST:a:a = "second"
TEST:a:a:a = "updated"
OVERRIDES = "a"
            "#,
        );
        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("updated".into()));
    }
    #[test]
    fn scoped_append_accepts_reversed_override_order() {
        let d = eval(
            r#"
TEST = "1"
TEST:b:a:append = "2"
OVERRIDES = "a:b:c"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("2".into()));
    }

    #[test]
    fn scoped_append_priority_is_independent_of_declaration_order() {
        for declarations in [
            "TEST:b:a:append = \"2\"\nTEST:a:b:append = \"3\"",
            "TEST:a:b:append = \"3\"\nTEST:b:a:append = \"2\"",
        ] {
            let d = eval(format!(
                r#"
TEST = "1"
{declarations}
OVERRIDES = "a:b:c"
            "#
            ));

            assert_eq!(
                get_var!(&d, "TEST").unwrap().as_deref(),
                Some("3"),
                "{declarations}"
            );
        }
    }

    #[test]
    fn longer_scoped_append_can_win_over_other_permutations() {
        let d = eval(
            r#"
TEST = "1"
TEST:a:b:append = "3"
TEST:b:a:append = "2"
TEST:a:b:a:append = "4"
OVERRIDES = "a:b:c"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("4".into()));
    }

    #[test]
    fn assignment_matches_active_overrides_in_reverse_order() {
        let d = eval(
            r#"
TEST = "1"
TEST:c:b = "2"
OVERRIDES = "a:b:c"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("2".into()));
    }

    #[test]
    fn repeated_selectors_win_in_either_declaration_order() {
        for (winner, other) in [("c:b:a:b:c", "a:b:c"), ("a:b:c:a", "a:b:c")] {
            for (first, second) in [(winner, other), (other, winner)] {
                let d = eval(format!(
                    r#"
TEST = "1"
TEST:{first} = "{first}"
TEST:{second} = "{second}"
OVERRIDES = "a:b:c"
                    "#
                ));
                assert_eq!(
                    get_var!(&d, "TEST").unwrap().as_deref(),
                    Some(winner),
                    "{first}, {second}"
                );
            }
        }
    }

    #[test]
    fn append_filter_matches_active_overrides_in_reverse_order() {
        let d = eval(
            r#"
TEST = "1"
TEST:append:b:a = "2"
OVERRIDES = "a:b:c"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("12".into()));
    }

    #[test]
    fn expanded_remove_applies_after_append() {
        let mut d = eval(
            r#"
TEST = "1 2 3"
TEST:${B} = "2"
TEST:append = " 2 4"
B = "remove"
            "#,
        );

        d.expand_keys().unwrap();

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("1  3  4".into()));
    }

    #[test]
    fn indirect_key_expansion_creates_a_remove_operation() {
        let mut d = eval(
            r#"
TEST = "1 2 3"
TEST:${${B}} = "2"
B = "${W}"
W = "Q"
Q = "remove"
            "#,
        );

        d.expand_keys().unwrap();

        assert_eq!(d.expand("TEST:${${B}}").unwrap(), "TEST:remove");
        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("1  3".into()));
    }

    #[test]
    fn indirect_key_expansion_appends_after_literal_appends() {
        let declarations = r#"
TEST = "1 2 3"
TEST:${${B}} = " 4 "
B = "${W}"
W = "Q"
Q = "append"
TEST:append = " 5 "
        "#;

        for (scoped, expected) in [
            ("", "1 2 3 5  4 "),
            ("TEST:b:append = \"OK\"\nOVERRIDES = \"b\"", "OK 5  4 "),
        ] {
            let mut d = eval(format!("{declarations}\n{scoped}"));
            d.expand_keys().unwrap();

            assert_eq!(d.expand("TEST:${${B}}").unwrap(), "TEST:append");
            assert_eq!(
                get_var!(&d, "TEST").unwrap().as_deref(),
                Some(expected),
                "{scoped}"
            );
        }
    }

    #[test]
    fn expanded_append_follows_literal_appends_in_declaration_order() {
        let mut d = eval(
            r#"
TEST = "base"
TEST:append = "1"
TEST${B} = " wat"
TEST:append = "2"

B = ":append"

        "#,
        );

        d.expand_keys().unwrap();
        assert_eq!(get_var!(&d, "TEST").unwrap().unwrap(), "base12 wat");
    }

    #[test]
    fn immediate_concatenation_preserves_operator_spacing() {
        for (operator, with_base, without_base) in [
            ("+=", "base 2", " 2"),
            (".=", "base2", "2"),
            ("=+", "2 base", "2 "),
            ("=.", "2base", "2"),
        ] {
            let d = eval(format!(
                r#"
ASSIGNED = "base"
ASSIGNED {operator} "2"
DEFAULTED ?= "base"
DEFAULTED {operator} "2"
UNASSIGNED {operator} "2"
            "#
            ));
            for key in ["ASSIGNED", "DEFAULTED"] {
                assert_eq!(
                    get_var!(&d, key).unwrap().as_deref(),
                    Some(with_base),
                    "{key} {operator}"
                );
            }
            assert_eq!(
                get_var!(&d, "UNASSIGNED").unwrap().as_deref(),
                Some(without_base),
                "{operator}"
            );
        }
    }

    #[test]
    fn weak_default_doc_example() {
        let d = eval(
            r#"
IMMEDIATE ??= "x"
IMMEDIATE += "y"
DEFERRED ??= "x"
DEFERRED:append = "y"
            "#,
        );
        assert_eq!(get_var!(&d, "IMMEDIATE").unwrap().as_deref(), Some(" y"));
        assert_eq!(get_var!(&d, "DEFERRED").unwrap().as_deref(), Some("xy"));
    }

    #[test]
    fn weak_default_priority() {
        let d = eval(
            r#"
TEST ??= "2"
TEST:a ??= "3"
TEST:a:b ??= "4"
TEST:b ??= "5"
OVERRIDES = "a:b"
            "#,
        );
        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("4".into()));
    }

    #[test]
    fn reads_can_suppress_the_requested_keys_weak_default() {
        let d = eval(
            r#"
TEST ??= "weak"
TEST:append = " tail"
SCOPED:a ??= "variant"
OVERRIDES = "a"
            "#,
        );

        assert_eq!(
            get_var!(
                &d,
                "TEST",
                expand = false,
                no_weak_default = true,
                parsing = true
            )
            .unwrap(),
            None
        );
        assert_eq!(
            get_var!(&d, "TEST", no_weak_default = true)
                .unwrap()
                .as_deref(),
            Some(" tail")
        );
        assert_eq!(
            get_var!(&d, "SCOPED:a", no_weak_default = true).unwrap(),
            None
        );
        assert_eq!(
            get_var!(&d, "SCOPED", no_weak_default = true)
                .unwrap()
                .as_deref(),
            Some("variant")
        );
    }

    #[test]
    fn weak_default_append() {
        let d = eval(
            r#"
TEST = ""
TEST:append = "wat"
TEST:a ??= "OK"
OVERRIDES = "a:b"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("OKwat".into()));
    }

    #[test]
    fn append_interactions() {
        let d = eval(
            r#"
TEST = "1"
TEST:a:b = "2"
TEST:a:b:a:append = "3"
TEST:a:b:a += "5"
TEST:a:b += "6"
OVERRIDES = "a:b"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some(" 53".into()));
    }

    #[test]
    fn more_synthesized_appends() {
        let mut d = eval(
            r#"
TEST = "1"
TEST:a:b = "2"
TEST:a:b:a:append = "3"
TEST:a:b:a += "5"
A = "a"
TEST:${A}:b:a:append = "7"
TEST:${A}:b:a:append = "7"
OVERRIDES = "a:b:c"
            "#,
        );

        d.expand_keys().unwrap();

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some(" 5377".into()));
    }

    #[test]
    fn more_synthesized_appends_2() {
        let mut d = eval(
            r#"
TEST = "1"
TEST:a:b = "2"
TEST:a:b:a:append = "3"
TEST:a:b:a += "5"
TEST:a:b += "6"
OP = "append"
TEST:a:b:${OP} = "Q"
A = "a"
TEST:${A}:b:a:${OP} = "7"
TEST:${A}:b:a:${OP} = "7"
TEST:a:append:${B} = "10"
OVERRIDES = "a:b:c"
            "#,
        );

        d.expand_keys().unwrap();

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some(" 537".into()));
    }

    #[test]
    fn assignment_default_precedence() {
        let d = eval(
            r#"
FIRST_DEFAULT ?= "first"
FIRST_DEFAULT ?= "second"
LAST_WEAK_DEFAULT ??= "first"
LAST_WEAK_DEFAULT ??= "second"
DEFAULT_OVER_WEAK_DEFAULT ??= "weak"
DEFAULT_OVER_WEAK_DEFAULT ?= "default"
ASSIGNMENT_OVER_DEFAULT ?= "default"
ASSIGNMENT_OVER_DEFAULT = "assigned"
ASSIGNMENT_OVER_WEAK_DEFAULT ??= "weak"
ASSIGNMENT_OVER_WEAK_DEFAULT = "assigned"
DEFAULT_AFTER_CONCATENATION += "first"
DEFAULT_AFTER_CONCATENATION ?= "default"
            "#,
        );

        for (key, expected) in [
            ("FIRST_DEFAULT", "first"),
            ("LAST_WEAK_DEFAULT", "second"),
            ("DEFAULT_OVER_WEAK_DEFAULT", "default"),
            ("ASSIGNMENT_OVER_DEFAULT", "assigned"),
            ("ASSIGNMENT_OVER_WEAK_DEFAULT", "assigned"),
            ("DEFAULT_AFTER_CONCATENATION", " first"),
        ] {
            assert_eq!(
                get_var!(&d, key).unwrap().as_deref(),
                Some(expected),
                "{key}"
            );
        }
    }

    #[test]
    fn weak_default_precedence() {
        let d = eval(
            r#"
TEST:a ??= "2"
TEST ?= "1"
OVERRIDES = "a:b:c"
            "#,
        );

        assert_eq!(get_var!(&d, "TEST").unwrap(), Some("2".into()));
    }

    #[test]
    fn key_expansion() {
        let mut d = eval(
            r#"
TEST${A} = "1"
TEST2 = "2"
A = "2"
            "#,
        );
        assert_eq!(get_var!(&d, "TEST${A}").unwrap(), Some("1".into()));

        d.expand_keys().unwrap();

        assert_eq!(get_var!(&d, "TEST2").unwrap(), Some("1".into()));
    }

    #[test_log::test]
    fn override_value_can_expand_a_key_to_an_append() {
        let mut d = eval(
            r#"
P = ""
P:a = "append"
Q = "base "
Q:${P} = "OK2"
Q:append = "me first"
OVERRIDES = "a"
            "#,
        );

        d.expand_keys().unwrap();

        assert_eq!(get_var!(&d, "Q").unwrap().unwrap(), "base me firstOK2");
    }

    #[test]
    fn direct_lookup_finds_an_inactive_variant_without_a_base() {
        let d = eval(
            r#"
P:inactive = ":)"
            "#,
        );
        assert_eq!(get_var!(&d, "P:inactive").unwrap().unwrap(), ":)");
    }

    #[test]
    fn base_append_applies_only_to_base_lookup() {
        let d = eval(
            r#"
P = "p"
P:t = "t"
P:inactive = ":)"
P:append = "base"
OVERRIDES = "t"
            "#,
        );

        assert_eq!(get_var!(&d, "P").unwrap().unwrap(), "tbase");

        // selected start values is P:t, so P:append doesn't apply
        assert_eq!(get_var!(&d, "P:t").unwrap().unwrap(), "t");
        assert_eq!(get_var!(&d, "P:inactive").unwrap().unwrap(), ":)");
    }

    #[test]
    fn direct_lookup_does_not_activate_append_filters() {
        let d = eval(
            r#"
P = "p"
P:inactive = ":)"
P:inactive:append = "@"
P:append:inactive = "!"
P:inactive:append:inactive = "?"
            "#,
        );
        // applies if P:inactive is selected as starting value
        // this :append only applies when 'inactive' is in override set, which it's not
        // applies if P:inactive is selected as starting value AND 'inactive' is in override set

        assert_eq!(get_var!(&d, "P").unwrap().unwrap(), "p");
        assert_eq!(get_var!(&d, "P:inactive").unwrap().unwrap(), ":)@");
    }

    #[test]
    fn direct_lookup_can_read_uppercase_names() {
        let d = eval(
            r#"
P = "p"
P:O = "t"
P:O:append = "!"
OVERRIDES = "O"
            "#,
        );
        assert!(get_var!(&d, "P:notexist").unwrap().is_none());
        assert_eq!(get_var!(&d, "P:O").unwrap().unwrap(), "t!");
    }

    #[test]
    fn direct_lookup_distinguishes_override_permutations() {
        let d = eval(
            r#"
Q = "q"
Q:a:b = "ab"
Q:b:a = "ba"
            "#,
        );
        assert_eq!(get_var!(&d, "Q:a:b").unwrap().unwrap(), "ab");
        assert_eq!(get_var!(&d, "Q:b:a").unwrap().unwrap(), "ba");
    }

    #[test]
    fn append_filters_use_active_overrides_even_on_direct_lookup() {
        for (overrides, expected) in [("", "base"), ("a:b:c", "different!?")] {
            let d = eval(format!(
                r#"
MY_VAR = "base"
MY_VAR:a = "different"
MY_VAR:a:append = "!"
MY_VAR:append:a = "?"
OVERRIDES = "{overrides}"
        "#
            ));

            assert_eq!(
                get_var!(&d, "MY_VAR").unwrap().as_deref(),
                Some(expected),
                "{overrides}"
            );
            assert_eq!(
                get_var!(&d, "MY_VAR:a").unwrap().as_deref(),
                Some("different!")
            );
        }
    }

    #[test]
    fn repeated_overrides_exclude_appends_on_other_scopes() {
        let mut d = eval(
            r#"
MY_VAR:a = "1"
MY_VAR:a:b = "2"
MY_VAR:a:b:a:b = "3"
MY_VAR:b:a:b:a = "4"
MY_VAR:a:a:b:b = "5"
MY_VAR:a:append:${B}:b = "7"
B = "a"
OVERRIDES = "a:b:c"
        "#,
        );

        d.expand_keys().unwrap();

        assert_eq!(get_var!(&d, "MY_VAR").unwrap().unwrap(), "5");
    }
}
