use super::{AssignedValue, DataSmart};
use crate::Value;
use crate::errors::DataSmartResult;
use crate::expansion_cache::Dependency;
use crate::variable_parser::ExactKey;
#[cfg(feature = "python")]
use std::collections::{HashMap, HashSet};

impl DataSmart {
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

    pub(super) fn remove_var_flags(&mut self, key: ExactKey<&str>) {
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
}
