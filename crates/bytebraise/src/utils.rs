use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};

use bytebraise_datasmart::petgraph2::DataSmart;
use bytebraise_util::split::contains_words;

pub fn which<P: AsRef<str>, I: AsRef<Path>>(
    path: P,
    item: I,
    reversed: bool,
    executable: bool,
) -> anyhow::Result<Option<PathBuf>> {
    let paths: Box<dyn Iterator<Item = &str>> = match reversed {
        false => Box::new(path.as_ref().split(':')),
        true => Box::new(path.as_ref().rsplit(':')),
    };

    let ret = paths
        .map(|path| PathBuf::from(path).join(item.as_ref()))
        .find(|path| {
            if path.exists() {
                if executable {
                    let metadata = path.metadata().unwrap();
                    if (metadata.permissions().mode() & 0o111) == 0 {
                        return false;
                    }
                }
                return true;
            }
            false
        })
        .map(|path| path.canonicalize().unwrap());

    Ok(ret)
}

pub fn contains<'a, V: AsRef<str>, C: AsRef<str>>(
    variable: V,
    check_values: C,
    true_value: &'a str,
    false_value: &'a str,
    d: &DataSmart,
) -> anyhow::Result<&'a str> {
    let value = d.get_var(variable.as_ref(), false, true, false)?;
    let matches = value
        .as_deref()
        .is_some_and(|value| contains_words(value, check_values.as_ref()));
    Ok(if matches { true_value } else { false_value })
}
