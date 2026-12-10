use super::DataSmart;
use crate::errors::DataSmartResult;
use crate::expansion_cache::Dependency;
use crate::overrides::OverrideRegistration;
use crate::variable_parser::{ExactKey, split_scope};
use anyhow::bail;
use std::fmt::Debug;

impl DataSmart {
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
}
