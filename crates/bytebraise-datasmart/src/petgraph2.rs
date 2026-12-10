/*!
Experimental implementation of BitBake data_smart with scoped variable declarations and dependency-based caching.

Implemented:
    - setVar/getVar/delVar
    - expandKeys/expandVarref
    - overrides
    - operators
    - scalar variables and varflags
    - expansion caching

Major todos:
    - Non-string containers and native operations - this should print 3:
        python() {
            d.setVar("TEST2", 1)
            d.setVar("TEST2:append", 2)
            bb.fatal("TEST2 = " + str(d.getVar("TEST2")))
        }
    - Variable history
*/

use crate::Value;
use crate::errors::{DataSmartError, DataSmartResult};
use crate::expansion_cache::{Dependency, ExpansionCache};
use crate::macros::get_var;
use crate::variable_operation::{NormalOperator, OverrideOperator};
use crate::variable_parser::VariableExpressionKind::{Assignment, OverrideOperation};
use crate::variable_parser::{
    BITBAKE_OVERRIDE_REGEX, BaseKey, ExactKey, parse_variable, scoped_key, split_scope,
};
use anyhow::{Context, bail};
#[cfg(feature = "python")]
use bytebraise_util::split::ReplaceFallible;
use bytebraise_util::split::{replace_all, split_filter_empty, split_keep};
use indexmap::{IndexMap, IndexSet};
use itertools::Itertools;
use petgraph::graph::NodeIndex;
use regex::{Captures, Regex};
use scopeguard::{ScopeGuard, defer, guard};
use std::cell::RefCell;
use std::collections::{HashMap, HashSet};
use std::fmt::Debug;
use std::sync::LazyLock;
#[cfg(feature = "python")]
use std::{cell::Cell, rc::Rc};

/// BitBake-compatible datastore for variable declarations, flags, and expansion.
#[derive(Debug, Default)]
pub struct DataSmart {
    /// Store shared with the read-only datastore handle used by inline Python.
    #[cfg(feature = "python")]
    state: Rc<Store>,
    /// Store owned directly when inline Python support is disabled.
    #[cfg(not(feature = "python"))]
    state: Store,
}

impl DataSmart {
    pub fn new() -> DataSmart {
        Self::default()
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn set_var<T: Into<String> + Debug, S: Into<String> + Debug>(
        &mut self,
        var: T,
        value: S,
        parsing: bool,
    ) -> DataSmartResult<()> {
        self.set_var_value(var, Value::Text(value.into()), parsing)
    }

    /// Set a value using the same assignment and override rules as `set_var`.
    pub fn set_var_value<T: Into<String> + Debug>(
        &mut self,
        var: T,
        value: Value,
        parsing: bool,
    ) -> DataSmartResult<()> {
        self.set_var_value_ex(var, value, parsing, NormalOperator::Assign)
    }

    pub(crate) fn set_var_ex<T: Into<String> + Debug, S: Into<String> + Debug>(
        &mut self,
        var: T,
        value: S,
        parsing: bool,
        normal_operator: NormalOperator,
    ) -> DataSmartResult<()> {
        let var = var.into();
        let key = ExactKey::new(var.as_str());
        // ?= skips the write if this exact key already has an explicit value.
        // Concatenation joins the new text with that raw value so references
        // can expand later.
        let Some(value) =
            normal_operator.evaluate_rhs(value.into(), || self.read_var(key, true, false, true))?
        else {
            // A ?= on a detached variant still registers it with its parents.
            self.register_overrides(key);
            return Ok(());
        };
        self.set_var_value_ex(var, Value::Text(value), parsing, normal_operator)
    }

    /// Set an ordinary string flag on the exact variable key.
    pub fn set_var_flag(&mut self, var: &str, flag: &str, value: impl Into<String>) {
        self.set_var_flag_value(var, flag, Value::Text(value.into()));
    }

    /// Set an ordinary flag on the exact variable key.
    pub fn set_var_flag_value(&mut self, var: &str, flag: &str, value: Value) {
        let key = ExactKey::new(var);
        self.var_flag_mut(key, flag).value = Some(value);
        self.invalidate(Dependency::VarFlag(key, flag));
    }

    pub(crate) fn set_var_flag_weak_default(&mut self, var: &str, flag: &str, value: String) {
        let key = ExactKey::new(var);
        self.var_flag_mut(key, flag).weak_default = Some(Value::Text(value));
        self.invalidate(Dependency::VarFlag(key, flag));
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn del_var<S: AsRef<str> + Debug>(&mut self, var: S) -> DataSmartResult<()> {
        self.delete_key(ExactKey::new(var.as_ref()));
        Ok(())
    }

    fn delete_key(&mut self, key: ExactKey<&str>) {
        // BitBake's delVar leaves an empty dictionary entry (even for a non-existent key).
        // Record that position because expandVarref visits keys in insertion order.
        self.state_mut().key_order.insert(key.to_owned());
        self.remove_var_flags(key);

        self.invalidate(Dependency::Variable(key));
        self.unregister_overrides(key);
        self.take_declaration(key);
    }

    /// Delete an explicitly set flag and its weak default, if any.
    pub fn del_var_flag(&mut self, var: &str, flag: &str) {
        let varflags = &mut self.state_mut().varflags;
        if let Some(flags) = varflags.get_mut(var)
            && flags.get(flag).is_some_and(|flag| flag.value.is_some())
        {
            flags.remove(flag);
            if flags.is_empty() {
                varflags.remove(var);
            }
            self.invalidate(Dependency::VarFlag(ExactKey::new(var), flag));
        }
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn rename_var<A: AsRef<str> + Debug, B: AsRef<str> + Debug>(
        &mut self,
        old: A,
        new: B,
    ) -> DataSmartResult<()> {
        let old = old.as_ref();
        let new = new.as_ref();

        if old == new {
            bail!("Calling renameVar with equivalent keys {old} is invalid");
        }

        self.rename_key(ExactKey::new(old), ExactKey::new(new), true)
    }

    /// Replace references in stored values with the referenced variable's current unexpanded value.
    pub fn expand_varref<S: AsRef<str>>(&mut self, variable: S) -> DataSmartResult<()> {
        let variable = variable.as_ref();
        let reference = format!("${{{variable}}}");
        let value = self.read_var(ExactKey::new(variable), false, false, false)?;

        // Runtime writes preserve the positions of all keys present at entry.
        for index in 0..self.state.key_order.len() {
            let key = &self.state.key_order[index];
            let Some(Value::Text(referrer)) =
                self.read_var(key.as_borrowed(), false, false, false)?
            else {
                continue;
            };
            if referrer.contains(&reference) {
                let value = value
                    .as_ref()
                    .with_context(|| {
                        format!("cannot expand reference to unset variable {variable}")
                    })?
                    .require_text(variable)?;
                self.set_var(
                    key.clone().into_inner(),
                    referrer.replace(&reference, value),
                    false,
                )?;
            }
        }

        Ok(())
    }

    #[tracing::instrument(skip_all)]
    pub fn expand_keys(&mut self) -> DataSmartResult<Vec<String>> {
        let mut renames = Vec::new();
        for key in self.get_all_keys()? {
            if !key.contains("${") {
                continue;
            }

            let expanded = self.expand(&key)?;
            if key == expanded {
                continue;
            }

            renames.push((key, expanded));
        }

        let mut old_keys = Vec::with_capacity(renames.len());
        for (old, new) in renames {
            tracing::trace!(%old, %new, "Rename expanded key");
            self.rename_key(
                ExactKey::new(old.as_str()),
                ExactKey::new(new.as_str()),
                false,
            )?;
            old_keys.push(old);
        }

        Ok(old_keys)
    }

    /// Copy the declarations into an independent datastore with empty caches.
    pub fn snapshot(&self) -> Self {
        let state = Store {
            declarations: self.state.declarations.clone(),
            key_order: self.state.key_order.clone(),
            varflags: self.state.varflags.clone(),
            override_registrations: self.state.override_registrations.clone(),
            ..Store::default()
        };
        Self {
            #[cfg(feature = "python")]
            state: Rc::new(state),
            #[cfg(not(feature = "python"))]
            state,
        }
    }

    /// Check whether the expanded variable contains every requested whitespace-separated word.
    pub fn contains_words(&self, var: &str, words: &str) -> DataSmartResult<bool> {
        let Some(value) = self.get_var(var, false, true, false)? else {
            return Ok(false);
        };

        let available: HashSet<_> = value.split_whitespace().collect();
        Ok(words
            .split_whitespace()
            .all(|word| available.contains(word)))
    }

    /// Read a variable as text, optionally expanding it.
    pub fn get_var<S: AsRef<str> + Debug>(
        &self,
        var: S,
        parsing: bool,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<String>> {
        let var = var.as_ref();
        let value = self.get_var_value(var, parsing, expand, no_weak_default)?;
        Ok(value
            .map(|value| value.into_text(|| var.to_owned()))
            .transpose()?)
    }

    /// Read a variable, optionally expanding its text.
    #[tracing::instrument(skip(self), ret)]
    pub fn get_var_value<S: AsRef<str> + Debug>(
        &self,
        var: S,
        parsing: bool,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<Value>> {
        self.read_var(
            ExactKey::new(var.as_ref()),
            parsing,
            expand,
            no_weak_default,
        )
    }

    fn read_var(
        &self,
        key: ExactKey<&str>,
        parsing: bool,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<Value>> {
        #[cfg(feature = "python")]
        let _scope = self.read_scope();
        self.cached_read(
            Dependency::Variable(key),
            expand && !parsing && !no_weak_default,
            || {
                let Some(resolved) = self.resolve_var(key, parsing, no_weak_default)? else {
                    return Ok(None);
                };

                if expand {
                    self.expand_resolved(key, &resolved.value, resolved.pending_removals)
                        .map(|expanded| Some(expanded.value))
                } else {
                    Ok(Some(resolved.value))
                }
            },
        )
    }

    /// Read an ordinary flag as text, optionally expanding it.
    pub fn get_var_flag(
        &self,
        var: &str,
        flag: &str,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<String>> {
        let value = self.get_var_flag_value(var, flag, expand, no_weak_default)?;
        Ok(value
            .map(|value| value.into_text(|| format!("{var}[{flag}]")))
            .transpose()?)
    }

    #[cfg(feature = "python")]
    pub(crate) fn get_var_flags(
        &self,
        var: &str,
        expand: Option<&HashSet<String>>,
        internal: bool,
    ) -> DataSmartResult<HashMap<String, Value>> {
        let _scope = self.read_scope();
        let mut result = HashMap::new();
        let expand_flag = |flag: &str| expand.is_some_and(|flags| flags.contains(flag));
        if let Some(flags) = self.state.varflags.get(var) {
            for flag in flags.keys() {
                if flag == "_content" || (!internal && flag.starts_with(['_', ':'])) {
                    continue;
                }
                if let Some(value) = self.get_var_flag_value(var, flag, expand_flag(flag), false)? {
                    result.insert(flag.clone(), value);
                }
            }
        }

        if internal
            && let Some(value) = self.get_var_value(var, true, expand_flag("_content"), true)?
        {
            result.insert("_content".to_owned(), value);
        }
        Ok(result)
    }

    /// Read a flag on the exact variable key, optionally expanding its text.
    ///
    /// Reading `_content` uses the variable's normal override selection instead.
    pub fn get_var_flag_value(
        &self,
        var: &str,
        flag: &str,
        expand: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<Value>> {
        let key = ExactKey::new(var);
        if flag == "_content" {
            return self.read_var(key, false, expand, no_weak_default);
        }

        #[cfg(feature = "python")]
        let _scope = self.read_scope();
        self.cached_read(
            Dependency::VarFlag(key, flag),
            expand && !no_weak_default,
            || {
                let Some(stored) = self
                    .state
                    .varflags
                    .get(key.as_str())
                    .and_then(|flags| flags.get(flag))
                else {
                    return Ok(None);
                };

                let Some(value) = stored.get(no_weak_default) else {
                    return Ok(None);
                };

                if expand && let Value::Text(text) = value {
                    return self
                        .expand_named(text, Some((key, Some(flag))))
                        .map(Value::Text)
                        .map(Some);
                }

                Ok(Some(value.clone()))
            },
        )
    }

    pub fn get_all_keys(&self) -> DataSmartResult<Vec<String>> {
        #[cfg(feature = "python")]
        let _scope = self.read_scope();
        self.compute_overrides()?;

        let override_state = RefCell::borrow(&self.state.active_overrides);
        let mut keys: HashSet<_> = self
            .state
            .declarations
            .iter()
            .flat_map(|(base, scopes)| scopes.keys().map(|scope| scoped_key(base, scope)))
            .chain(self.state.varflags.keys().cloned())
            .collect();

        if let Some(active_overrides) = override_state.as_ref() {
            keys.extend(
                self.state
                    .override_registrations
                    .iter()
                    .filter(|(_, registrations)| {
                        registrations
                            .iter()
                            .any(|entry| entry.is_active(active_overrides))
                    })
                    .map(|(key, _)| key.clone()),
            );
        }

        Ok(keys
            .into_iter()
            .map(ExactKey::into_inner)
            .sorted()
            .collect_vec())
    }

    #[tracing::instrument(skip(self), ret)]
    pub fn expand<S: AsRef<str> + Debug>(&self, value: S) -> DataSmartResult<String> {
        self.expand_named(value.as_ref(), None)
    }

    pub(crate) fn expand_named(
        &self,
        value: &str,
        _name: Option<(ExactKey<&str>, Option<&str>)>,
    ) -> DataSmartResult<String> {
        #[cfg(feature = "python")]
        let _scope = self.read_scope();
        let mut value = value.to_owned();

        while value.contains("${") {
            let new_value = replace_all(
                &VAR_EXPANSION_REGEX,
                value.as_str(),
                |caps: &Captures| -> DataSmartResult<String> {
                    let match_str = caps.get(0).unwrap().as_str();
                    let referenced_var = &match_str[2..match_str.len() - 1];

                    if !self
                        .state
                        .expanding_vars
                        .borrow_mut()
                        .insert(referenced_var.to_owned())
                    {
                        return Err(DataSmartError::RecursiveReferenceError {
                            var: referenced_var.to_owned(),
                        }
                        .into());
                    }

                    defer! {
                        self.state.expanding_vars.borrow_mut().remove(referenced_var);
                    }

                    Ok(get_var!(self, referenced_var)?.unwrap_or_else(|| match_str.to_owned()))
                },
            )?;

            let new_value = if new_value.contains("${@") {
                #[cfg(feature = "python")]
                {
                    PYTHON_EXPANSION_REGEX
                        .replace_fallible(&new_value, |caps: &Captures| {
                            self.expand_python(caps.get(0).unwrap().as_str(), _name)
                        })?
                        .into_owned()
                }
                #[cfg(not(feature = "python"))]
                {
                    if let Some(expression) = PYTHON_EXPANSION_REGEX.find(&new_value) {
                        bail!(
                            "built without Python support, but attempted to expand {}",
                            expression.as_str()
                        );
                    }
                    new_value
                }
            } else {
                new_value
            };

            if value == new_value {
                break;
            }
            value = new_value;
        }

        Ok(value)
    }

    #[cfg(feature = "python")]
    pub(crate) fn python_read_handle(&self) -> Self {
        Self {
            state: Rc::clone(&self.state),
        }
    }

    #[tracing::instrument(skip(self), ret)]
    fn set_var_value_ex<T: Into<String> + Debug>(
        &mut self,
        var: T,
        value: Value,
        parsing: bool,
        normal_operator: NormalOperator,
    ) -> DataSmartResult<()> {
        let var = var.into();
        let parsed = parse_variable(&var);
        // Weak default assignment cannot use override operations
        if matches!(parsed.kind, OverrideOperation { .. })
            && normal_operator == NormalOperator::WeakDefault
        {
            return Ok(());
        }

        let runtime_assignment =
            !parsing && parsed.kind == Assignment && normal_operator == NormalOperator::Assign;
        if runtime_assignment {
            self.clear_runtime_overrides(ExactKey::new(var.as_str()))?;
        }

        let assignment_key = scoped_key(&parsed.var_base, &parsed.scope);
        self.register_overrides(assignment_key.as_borrowed());
        let variable = self.declaration_mut(parsed.var_base, parsed.scope);
        if runtime_assignment {
            variable.operations.clear();
        }
        match parsed.kind {
            Assignment if normal_operator == NormalOperator::WeakDefault => {
                variable.content.weak_default = Some(value);
            }
            Assignment => variable.content.value = Some(value),
            OverrideOperation { operator, filter } => {
                variable.operations.push(DeferredOperation {
                    operator,
                    filter,
                    value,
                });
            }
        }

        self.invalidate(Dependency::Variable(assignment_key.as_borrowed()));
        self.state_mut().key_order.insert(assignment_key);

        Ok(())
    }

    fn clear_runtime_overrides(&mut self, key: ExactKey<&str>) -> DataSmartResult<()> {
        let Some(registrations) = self.state.override_registrations.get(key.as_str()) else {
            return Ok(());
        };

        let variants = {
            #[cfg(feature = "python")]
            let _scope = self.read_scope();
            self.compute_overrides()?;
            let active = self.state.active_overrides.borrow();
            registrations
                .iter()
                .filter(|entry| {
                    active
                        .as_ref()
                        .is_some_and(|active| entry.is_active(active))
                })
                .map(|entry| entry.key.clone())
                .collect_vec()
        };

        for variant in variants {
            self.delete_key(variant.as_borrowed());
        }
        self.state_mut().override_registrations.remove(key.as_str());
        Ok(())
    }

    fn rename_key(
        &mut self,
        old: ExactKey<&str>,
        new: ExactKey<&str>,
        recurse: bool,
    ) -> DataSmartResult<()> {
        if old == new {
            return Ok(());
        }

        let registrations = self.state.override_registrations.get(old.as_str()).cloned();
        let source = self.take_declaration(old);
        if source.is_none() && registrations.is_none() {
            return Ok(());
        }

        self.invalidate(Dependency::Variable(old));
        self.invalidate(Dependency::Variable(new));

        let source = source.unwrap_or_default();
        let value = source.content.value.or(source.content.weak_default);
        let moved_value = value.is_some();
        if let Some(value) = value {
            self.set_var_value(new.as_str(), value, true)?;
        }

        // The raw value of a rename to X:append appends to X. Deferred operations
        // belong to the literal destination key, just like BitBake's operator flags.
        if !source.operations.is_empty() {
            let (base, scope) = split_scope(new);
            self.declaration_mut(base, scope)
                .operations
                .extend(source.operations);
            self.state_mut().key_order.insert(new.to_owned());
        }

        if let Some(registrations) = registrations {
            self.state_mut()
                .override_registrations
                .insert(new.to_owned(), Vec::new());
            for entry in registrations {
                let destination =
                    ExactKey::new(entry.key.as_str().replace(old.as_str(), new.as_str()));
                self.state_mut()
                    .override_registrations
                    .entry(new.to_owned())
                    .or_default()
                    .push(OverrideRegistration {
                        key: destination.clone(),
                        selector: entry.selector,
                    });

                if recurse {
                    self.rename_key(entry.key.as_borrowed(), destination.as_borrowed(), true)?;
                }
            }
        }

        if !moved_value {
            self.register_overrides(new);
        }
        self.unregister_overrides(old);
        self.remove_var_flags(old);
        self.state_mut().key_order.insert(old.to_owned());
        Ok(())
    }

    fn register_overrides(&mut self, key: ExactKey<&str>) {
        for (parent, selector) in override_parents(key) {
            let variants = self
                .state_mut()
                .override_registrations
                .entry(parent.to_owned())
                .or_default();
            let registration = OverrideRegistration {
                key: key.to_owned(),
                selector: split_overrides(selector),
            };
            if !variants.contains(&registration) {
                variants.push(registration);
                self.invalidate(Dependency::Variable(parent));
            }
        }
    }

    fn unregister_overrides(&mut self, key: ExactKey<&str>) {
        self.state_mut().override_registrations.remove(key.as_str());
        for (parent, selector) in override_parents(key) {
            if let Some(registrations) = self
                .state_mut()
                .override_registrations
                .get_mut(parent.as_str())
                && let Some(index) = registrations.iter().position(|entry| {
                    entry.key.as_borrowed() == key
                        && entry
                            .selector
                            .iter()
                            .map(String::as_str)
                            .eq(selector.split(':'))
                })
            {
                registrations.remove(index);
                self.invalidate(Dependency::Variable(parent));
            }
        }
    }

    fn remove_var_flags(&mut self, key: ExactKey<&str>) {
        if let Some(flags) = self.state_mut().varflags.remove(key.as_str()) {
            for flag in flags.keys() {
                self.invalidate(Dependency::VarFlag(key, flag));
            }
        }
    }

    fn var_flag_mut(&mut self, key: ExactKey<&str>, flag: &str) -> &mut AssignedValue {
        let state = self.state_mut();
        state.key_order.insert(key.to_owned());
        state
            .varflags
            .entry(key.to_owned())
            .or_default()
            .entry(flag.to_owned())
            .or_default()
    }

    fn declaration_mut(&mut self, base: BaseKey, scope: Vec<String>) -> &mut ScopedVariable {
        self.state_mut()
            .declarations
            .entry(base)
            .or_default()
            .entry(scope)
            .or_default()
    }

    fn take_declaration(&mut self, key: ExactKey<&str>) -> Option<ScopedVariable> {
        let (base, scope) = split_scope(key);
        let declarations = &mut self.state_mut().declarations;
        let scopes = declarations.get_mut(&base)?;
        let variable = scopes.remove(&scope)?;
        if scopes.is_empty() {
            declarations.remove(&base);
        }
        Some(variable)
    }

    fn invalidate(&mut self, key: Dependency<'_>) {
        let state = self.state_mut();
        if state.expansion_cache.get_mut().invalidate(key) {
            *state.active_overrides.get_mut() = None;
        }
    }

    fn state_mut(&mut self) -> &mut Store {
        #[cfg(feature = "python")]
        return Rc::get_mut(&mut self.state).expect("Python datastore view still active");

        #[cfg(not(feature = "python"))]
        &mut self.state
    }

    /// Return the variable's unexpanded value and any `:remove` expressions to apply after expansion.
    /// During parsing, read the exact key's explicit value or its weak default if allowed.
    /// For a normal read, select the active override variant if one applies, then apply
    /// matching `:append` and `:prepend` operations.
    fn resolve_var(
        &self,
        key: ExactKey<&str>,
        parsing: bool,
        no_weak_default: bool,
    ) -> DataSmartResult<Option<ResolvedValue<'_>>> {
        let (base, scope) = split_scope(key);
        let var = key.as_str();
        let variable = self
            .state
            .declarations
            .get(&base)
            .and_then(|scopes| scopes.get(&scope));
        let raw_value = variable.and_then(|v| v.content.get(no_weak_default));
        let operations = variable.map_or(&[][..], |v| v.operations.as_slice());
        let registrations = self
            .state
            .override_registrations
            .get(var)
            .map(Vec::as_slice)
            .unwrap_or_default();

        if parsing || (operations.is_empty() && registrations.is_empty()) {
            return Ok(raw_value.cloned().map(|value| ResolvedValue {
                value,
                pending_removals: HashSet::new(),
            }));
        }

        if !registrations.is_empty() || operations.iter().any(|op| !op.filter.is_empty()) {
            self.state
                .expansion_cache
                .borrow_mut()
                .observe(Dependency::ActiveOverrides);
            self.compute_overrides()?;
        }
        let override_state = self.state.active_overrides.borrow();
        let empty_overrides = ActiveOverrides::default();
        let override_state = override_state.as_ref().unwrap_or(&empty_overrides);

        let override_value = if let Some(target) = select_override(registrations, override_state) {
            self.state
                .expansion_cache
                .borrow_mut()
                .observe(Dependency::Variable(target));
            // Resolve the selected key with its own overrides and weak default.
            self.resolve_var(target, false, false)?
                .map(|value| (target, value))
        } else {
            None
        };

        let (mut value, mut pending_removals) = if let Some((target, selected)) = override_value {
            // Carry only expressions that removed a word from the selected variant.
            let expanded =
                self.expand_resolved(target, &selected.value, selected.pending_removals)?;
            (Some(selected.value), expanded.matched_removals)
        } else {
            (raw_value.cloned(), HashSet::new())
        };

        for operator in [
            OverrideOperator::Append,
            OverrideOperator::Prepend,
            OverrideOperator::Remove,
        ] {
            for op in operations
                .iter()
                .filter(|op| op.operator == operator && override_state.contains_all(&op.filter))
            {
                match operator {
                    OverrideOperator::Remove => {
                        pending_removals.insert(&op.value);
                    }
                    OverrideOperator::Append | OverrideOperator::Prepend => {
                        let rhs = op.value.require_text(var)?;
                        let mut text = value
                            .take()
                            .map(|v| v.into_text(|| var.to_owned()))
                            .transpose()?
                            .unwrap_or_default();
                        if operator == OverrideOperator::Append {
                            text.push_str(rhs);
                        } else {
                            text.insert_str(0, rhs);
                        }
                        value = Some(Value::Text(text));
                    }
                }
            }
        }

        Ok(value.map(|value| ResolvedValue {
            value,
            pending_removals,
        }))
    }

    fn compute_overrides(&self) -> DataSmartResult<()> {
        const MAX_PASSES: usize = 10;

        let Ok(_computing) = self.state.inside_compute_overrides.try_borrow_mut() else {
            return Ok(());
        };
        if self.state.active_overrides.borrow().is_some() {
            return Ok(());
        }

        // The lookup that triggered this calculation can already be inside an expansion.
        let caller_references = self.state.expanding_vars.take();
        defer! {
            self.state.expanding_vars.replace(caller_references);
        }

        let override_node = self
            .state
            .expansion_cache
            .borrow_mut()
            .node(Dependency::ActiveOverrides);
        #[cfg(feature = "python")]
        let expansions = self.state.python.expansions.get();
        self.observe_dependencies(override_node, || {
            // A failed expansion must not leave a provisional override set cached.
            let pending = guard(&self.state.active_overrides, |active| {
                active.borrow_mut().take();
            });

            // Keep dependencies from every pass, including the inputs to the initial selection.
            for _ in 0..MAX_PASSES {
                let value = self.get_var_value("OVERRIDES", false, true, false)?;
                let overrides = match value.as_ref() {
                    None | Some(Value::Bool(false) | Value::Integer(0)) => "",
                    Some(value) => value.require_text("OVERRIDES")?,
                };
                let next = ActiveOverrides::parse(overrides);
                let mut active = self.state.active_overrides.borrow_mut();
                if active.as_ref() == Some(&next) {
                    ScopeGuard::into_inner(pending);
                    return Ok(());
                }
                *active = Some(next);
            }
            bail!("OVERRIDES did not stabilize after {MAX_PASSES} expansion passes")
        })?;
        #[cfg(feature = "python")]
        self.state
            .python
            .volatile_overrides
            .set(self.state.python.expansions.get() != expansions);
        Ok(())
    }

    fn expand_resolved<'a>(
        &self,
        key: ExactKey<&str>,
        value: &Value,
        pending_removals: HashSet<&'a Value>,
    ) -> DataSmartResult<ExpandedValue<'a>> {
        let var = key.as_str();
        let Value::Text(text) = value else {
            if !pending_removals.is_empty()
                && !matches!(value, Value::Bool(false) | Value::Integer(0))
            {
                return Err(value.expected_text(format!("{var}:remove")).into());
            }

            return Ok(ExpandedValue {
                value: value.clone(),
                matched_removals: HashSet::new(),
            });
        };

        let value = self.expand_named(text, Some((key, None)))?;
        if value.is_empty() || pending_removals.is_empty() {
            return Ok(ExpandedValue {
                value: Value::Text(value),
                matched_removals: HashSet::new(),
            });
        }

        let mut removals_by_word = HashMap::new();
        for expression in pending_removals {
            let text = expression
                .as_str()
                .ok_or_else(|| expression.expected_text(format!("{var}:remove")))?;
            for word in self
                .expand_named(text, Some((key, None)))?
                .split_whitespace()
            {
                removals_by_word
                    .entry(word.to_owned())
                    .or_insert_with(Vec::new)
                    .push(expression);
            }
        }

        let mut matched_removals = HashSet::new();
        let value = split_keep(&WHITESPACE_REGEX, &value)
            .into_iter()
            .filter(|word| {
                if let Some(expressions) = removals_by_word.get(*word) {
                    matched_removals.extend(expressions.iter().copied());
                    false
                } else {
                    true
                }
            })
            .collect();
        Ok(ExpandedValue {
            value: Value::Text(value),
            matched_removals,
        })
    }

    #[cfg(feature = "python")]
    fn expand_python(
        &self,
        expression: &str,
        name: Option<(ExactKey<&str>, Option<&str>)>,
    ) -> DataSmartResult<String> {
        if VAR_EXPANSION_REGEX.is_match(expression) {
            return Ok(expression.to_owned());
        }

        let target = match name {
            Some((var, Some(flag))) => PythonExpansion::Flag(var.to_owned(), flag.to_owned()),
            Some((var, None)) => PythonExpansion::Variable(var.to_owned()),
            None => PythonExpansion::Expression(expression.to_owned()),
        };
        let python = &self.state.python;
        {
            let mut active = python.active.borrow_mut();
            if active.contains(&target) {
                return Err(DataSmartError::RecursiveReferenceError {
                    var: name
                        .map_or(expression, |(var, _)| var.into_inner())
                        .to_owned(),
                }
                .into());
            }
            active.push(target);
        }
        defer! {
            python.active.borrow_mut().pop();
        }
        python
            .expansions
            .set(python.expansions.get().wrapping_add(1));
        crate::python::eval_inline(self, expression)
    }

    fn cached_read(
        &self,
        key: Dependency<'_>,
        cacheable: bool,
        read: impl FnOnce() -> DataSmartResult<Option<Value>>,
    ) -> DataSmartResult<Option<Value>> {
        let mut cache = self.state.expansion_cache.borrow_mut();
        cache.observe(key);
        if !cacheable || self.state.inside_compute_overrides.try_borrow().is_err() {
            drop(cache);
            return read();
        }

        let node = cache.node(key);
        if let Some(value) = cache.value(node) {
            return Ok(value.clone());
        }
        drop(cache);

        #[cfg(feature = "python")]
        let expansions = self.state.python.expansions.get();
        let value = self.observe_dependencies(node, read)?;
        #[cfg(feature = "python")]
        // A Python expression may depend on state outside the datastore.
        if self.state.python.expansions.get() != expansions
            || self.state.python.volatile_overrides.get()
        {
            return Ok(value);
        }

        self.state
            .expansion_cache
            .borrow_mut()
            .store(node, value.clone());
        Ok(value)
    }

    fn observe_dependencies<T>(
        &self,
        node: NodeIndex,
        evaluate: impl FnOnce() -> DataSmartResult<T>,
    ) -> DataSmartResult<T> {
        self.state.expansion_cache.borrow_mut().begin(node);
        let observation = guard(&self.state.expansion_cache, |cache| {
            cache.borrow_mut().finish(false);
        });
        let result = evaluate()?;
        ScopeGuard::into_inner(observation)
            .borrow_mut()
            .finish(true);
        Ok(result)
    }

    #[cfg(feature = "python")]
    fn read_scope(&self) -> impl Drop + '_ {
        let python = &self.state.python;
        python.read_depth.set(python.read_depth.get() + 1);
        guard((), |_| {
            let depth = python.read_depth.get() - 1;
            python.read_depth.set(depth);
            if depth == 0 && python.volatile_overrides.replace(false) {
                self.state.active_overrides.borrow_mut().take();
            }
        })
    }
}

/// Stored declarations and the cache and bookkeeping used to resolve reads.
#[derive(Debug, Default)]
struct Store {
    /// Exact declarations indexed first by base variable and then by override scope.
    declarations: HashMap<BaseKey, HashMap<Vec<String>, ScopedVariable>>,
    /// Insertion order used by `expand_varref`, including positions reserved by deletions.
    key_order: IndexSet<ExactKey>,
    /// Ordinary flags indexed by literal variable key and flag name, even for unset variables.
    varflags: HashMap<ExactKey, HashMap<String, AssignedValue>>,
    /// Override variants in registration order for each parent key.
    override_registrations: HashMap<ExactKey, Vec<OverrideRegistration>>,
    /// Expanded lookup results and the dependencies used to invalidate them.
    expansion_cache: RefCell<ExpansionCache>,
    /// Variable references on the current expansion path, tracked to detect recursion.
    expanding_vars: RefCell<HashSet<String>>,
    /// Ordered overrides, including the provisional set while `OVERRIDES` is being computed.
    active_overrides: RefCell<Option<ActiveOverrides>>,
    /// Held mutably during override computation to prevent reentry and bypass cached reads.
    inside_compute_overrides: RefCell<()>,
    /// Read and expansion tracking shared with inline Python.
    #[cfg(feature = "python")]
    python: PythonState,
}

/// Active overrides with order-sensitive equality for precedence and convergence.
#[derive(Debug, Default)]
struct ActiveOverrides(
    /// Unique names in the order they appear in `OVERRIDES`.
    IndexSet<String>,
);

impl ActiveOverrides {
    fn parse(value: &str) -> Self {
        Self(split_filter_empty(value, ":").map(String::from).collect())
    }

    fn contains_all<'a>(&self, required: impl IntoIterator<Item = &'a String>) -> bool {
        required.into_iter().all(|name| self.0.contains(name))
    }

    fn iter(&self) -> impl Iterator<Item = &String> {
        self.0.iter()
    }
}

impl PartialEq for ActiveOverrides {
    fn eq(&self, other: &Self) -> bool {
        self.0.as_slice() == other.0.as_slice()
    }
}

impl Eq for ActiveOverrides {}

/// Declarations stored for one exact variable key.
#[derive(Clone, Debug, Default)]
struct ScopedVariable {
    /// Explicit and weak default assignments for the variable itself.
    content: AssignedValue,
    /// Deferred `:append`, `:prepend`, and `:remove` operations in declaration order.
    operations: Vec<DeferredOperation>,
}

/// Values assigned to a variable or flag, with explicit assignments taking precedence.
#[derive(Clone, Debug, Default)]
struct AssignedValue {
    /// Current explicit value, if assigned.
    value: Option<Value>,
    /// Fallback from `??=`, used when the read allows weak defaults.
    weak_default: Option<Value>,
}

impl AssignedValue {
    fn get(&self, no_weak_default: bool) -> Option<&Value> {
        self.value
            .as_ref()
            .or_else(|| self.weak_default.as_ref().filter(|_| !no_weak_default))
    }
}

/// An override-style operation applied when the owning variable is read.
#[derive(Clone, Debug)]
struct DeferredOperation {
    /// The append, prepend, or remove action.
    operator: OverrideOperator,
    /// Overrides that must all be active. An empty filter applies unconditionally.
    filter: IndexSet<String>,
    /// Right-hand-side value supplied to the operation.
    value: Value,
}

/// Links a variant key to a parent key in `Store::override_registrations`.
/// For `ITEM:a:b`, the selector is `[a, b]` under `ITEM` and `[b]` under `ITEM:a`.
#[derive(Clone, Debug, Eq, PartialEq)]
struct OverrideRegistration {
    /// Full key of the variant to resolve when selected.
    key: ExactKey,
    /// Overrides that must all be active for this variant to apply to the parent.
    selector: Vec<String>,
}

impl OverrideRegistration {
    fn is_active(&self, active_overrides: &ActiveOverrides) -> bool {
        active_overrides.contains_all(&self.selector)
    }
}

/// Tracks inline Python evaluation across nested datastore reads.
#[cfg(feature = "python")]
#[derive(Debug, Default)]
struct PythonState {
    /// Number of open read scopes. The outermost scope clears volatile overrides on exit.
    read_depth: Cell<usize>,
    /// Counter used to detect whether a read or override computation evaluated Python.
    expansions: Cell<u64>,
    /// Whether computing the current overrides ran Python, limiting their reuse to this read.
    volatile_overrides: Cell<bool>,
    /// Stack of Python expansion targets used to detect recursive evaluation.
    active: RefCell<Vec<PythonExpansion>>,
}

#[cfg(feature = "python")]
#[derive(Debug, Eq, PartialEq)]
enum PythonExpansion {
    Variable(ExactKey),
    Flag(ExactKey, String),
    Expression(String),
}

/// Result of resolving a lookup before reference expansion and word removal.
struct ResolvedValue<'a> {
    /// Unexpanded value with any applicable appends and prepends applied.
    value: Value,
    /// Borrowed `:remove` expressions to expand and apply after expanding the value.
    pending_removals: HashSet<&'a Value>,
}

/// Result of reference expansion and word removal.
struct ExpandedValue<'a> {
    /// Expanded value after removing matching words.
    value: Value,
    /// Borrowed `:remove` expressions that removed a word and can carry over to a parent lookup.
    matched_removals: HashSet<&'a Value>,
}

// BitBake reduces all active override variants together. Distinct selectors can collapse to the same
// key, so insertion order and replacement behavior are part of selection semantics.
fn select_override<'a>(
    registrations: &'a [OverrideRegistration],
    active_overrides: &ActiveOverrides,
) -> Option<ExactKey<&'a str>> {
    let mut active: IndexMap<_, _> = registrations
        .iter()
        .filter(|entry| entry.is_active(active_overrides))
        .map(|entry| (entry.selector.clone(), entry.key.as_borrowed()))
        .collect();

    let mut selected = None;
    let mut modified = true;
    while modified {
        modified = false;

        for active_override in active_overrides.iter() {
            let selectors = active.keys().cloned().collect_vec();
            for selector in selectors {
                if selector.last() != Some(active_override) {
                    continue;
                }
                let Some(target_key) = active.shift_remove(&selector) else {
                    continue;
                };

                if selector.len() == 1 {
                    selected = Some(target_key);
                    continue;
                }

                let reduced_selector = selector
                    .into_iter()
                    .enumerate()
                    .filter_map(|(index, part)| {
                        (index == 0 || &part != active_override).then_some(part)
                    })
                    .collect();
                // Replacing a selector keeps its position. A new selector is appended.
                active.insert(reduced_selector, target_key);
                modified = true;
            }
        }
    }

    selected
}

fn override_parents(key: ExactKey<&str>) -> impl Iterator<Item = (ExactKey<&str>, &str)> {
    let key = key.into_inner();
    key.match_indices(':')
        .rev()
        .map(|(index, _)| (&key[..index], &key[index + 1..]))
        .take_while(|(parent, selector)| {
            !parent.is_empty() && BITBAKE_OVERRIDE_REGEX.is_match(selector)
        })
        .map(|(parent, selector)| (ExactKey::new(parent), selector))
}

fn split_overrides<S: AsRef<str>>(input: S) -> Vec<String> {
    split_filter_empty(input.as_ref(), ":")
        .map(String::from)
        .collect()
}

// TODO: check for latest version in upstream bitbake
static VAR_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{[a-zA-Z0-9\-_+./~]+?}").unwrap());

static PYTHON_EXPANSION_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"\$\{@(?:\{.*?\}|.)+?\}").unwrap());

static WHITESPACE_REGEX: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\s").unwrap());

#[cfg(test)]
#[path = "tests/expansion_cache.rs"]
mod cache_tests;
