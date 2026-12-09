use crate::evaluate::{inherit, parse_config_file};
use crate::utils::which;
use anyhow::{Context, ensure};
use bytebraise_datasmart::petgraph2::DataSmart;
use std::env::VarError;
use std::path::{Path, PathBuf};

pub fn find_top_dir() -> anyhow::Result<Option<PathBuf>> {
    let mut data = DataSmart::new();
    let bbpath = match std::env::var("BBPATH") {
        Ok(value) => {
            data.set_var("BBPATH", value.as_str(), false)?;
            Some(value)
        }
        Err(VarError::NotPresent) => None,
        Err(error) => return Err(error.into()),
    };

    if let Some(file) = find_config_file("bblayers.conf", &data)? {
        return Ok(Some(config_root(&file)?.to_path_buf()));
    }

    if let Some(bbpath) = bbpath
        && let Some(file) = which(bbpath, "conf/bitbake.conf", false, false)?
    {
        return Ok(Some(config_root(&file)?.to_path_buf()));
    }

    Ok(None)
}

fn config_root(file: &Path) -> anyhow::Result<&Path> {
    file.parent().and_then(Path::parent).with_context(|| {
        format!(
            "configuration file has no root directory: {}",
            file.display()
        )
    })
}

pub fn find_config_file(
    config_file_name: &str,
    data: &DataSmart,
) -> anyhow::Result<Option<PathBuf>> {
    let bbpath = data
        .get_var("BBPATH", false, true, false)?
        .unwrap_or_default();
    let entries = bbpath.split(':').map(Path::new);
    let cwd = std::env::current_dir()?;

    for search_path in entries.chain(cwd.ancestors()) {
        let candidate = search_path.join("conf").join(config_file_name);
        if candidate.try_exists()? {
            let candidate = candidate.canonicalize()?;
            return Ok(Some(candidate));
        }
    }

    Ok(None)
}

#[derive(Default)]
pub struct CookerDataBuilder {
    data: DataSmart,
}

impl CookerDataBuilder {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn parse_base_configuration(&self) -> anyhow::Result<()> {
        self.parse_configuration_files()?;
        Ok(())
    }

    pub fn parse_configuration_files(&self) -> anyhow::Result<DataSmart> {
        let layer_config = find_config_file("bblayers.conf", &self.data)?
            .context("could not find conf/bblayers.conf")?;
        self.parse_configuration(&layer_config)
    }

    fn parse_configuration(&self, layer_config: &Path) -> anyhow::Result<DataSmart> {
        let mut data = self.data.snapshot();

        // TODO multiconfig and prefiles
        data.set_var("BB_CURRENT_MC", "default", false)?;
        let root = config_root(layer_config)?;
        data.set_var(
            "TOPDIR",
            root.to_str().context("TOPDIR is not UTF-8")?,
            false,
        )?;
        parse_config_file(layer_config, &mut data)?;

        let layers = data
            .get_var("BBLAYERS", false, true, false)?
            .unwrap_or_default();
        let layers = layers.split_whitespace().map(Path::new);
        for layer in layers.clone() {
            ensure!(
                layer.is_dir(),
                "layer directory does not exist: {}",
                layer.display()
            );
        }

        for layer in layers {
            let name = layer.to_str().context("LAYERDIR is not UTF-8")?;
            data.set_var("LAYERDIR", name, false)?;
            data.set_var("LAYERDIR_RE", regex::escape(name), false)?;
            parse_config_file(layer.join("conf/layer.conf"), &mut data)?;
            data.expand_varref("LAYERDIR")?;
            data.expand_varref("LAYERDIR_RE")?;
        }

        data.del_var("LAYERDIR")?;
        data.del_var("LAYERDIR_RE")?;
        parse_config_file("conf/bitbake.conf", &mut data)?;

        inherit("base", &mut data)?;
        let classes = data
            .get_var("INHERIT", false, true, false)?
            .unwrap_or_default();
        for class in classes.split_whitespace() {
            inherit(class, &mut data).with_context(|| format!("unable to inherit {class}"))?;
        }

        Ok(data)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use bytebraise_datasmart::Value;
    use std::fs;

    fn write(root: &Path, name: &str, contents: &str) {
        let file = root.join(name);
        fs::create_dir_all(file.parent().unwrap()).unwrap();
        fs::write(file, contents).unwrap();
    }

    #[test]
    fn configuration_loads_two_layers_then_the_base_and_inherited_classes() {
        let fixture = tempfile::tempdir().unwrap();
        let root = fixture.path().canonicalize().unwrap();
        write(
            &root,
            "conf/bblayers.conf",
            r#"
BBLAYERS = "${TOPDIR}/meta.one ${TOPDIR}/meta.two"
"#,
        );
        write(
            &root,
            "meta.one/conf/layer.conf",
            r#"
BBPATH = "${LAYERDIR}"
BBFILES += "${LAYERDIR}/recipes/*.bb"
FIRST_PATTERN = "^${LAYERDIR_RE}/"
"#,
        );
        write(
            &root,
            "meta.two/conf/layer.conf",
            r#"
BBPATH .= ":${LAYERDIR}"
BBFILES += "${LAYERDIR}/recipes/*.bb"
SECOND_PATTERN = "^${LAYERDIR_RE}/"
"#,
        );
        write(
            &root,
            "meta.one/conf/bitbake.conf",
            r#"
include fragment.inc
include absent.inc
require required.inc
ORDER = "${FRAGMENT}:${REQUIRED}"
export CAPTURED := "${ORDER}"
INHERIT = "extra"
"#,
        );
        write(&root, "meta.one/fragment.inc", "FRAGMENT = \"wrong\"\n");
        write(
            &root,
            "meta.one/conf/fragment.inc",
            "FRAGMENT = \"nearby\"\n",
        );
        write(&root, "meta.two/required.inc", "REQUIRED = \"required\"\n");
        write(
            &root,
            "meta.one/classes/base.bbclass",
            r#"
ORDER .= ":base"
do_smoke() {
    echo smoke
}
addtask smoke
"#,
        );
        write(
            &root,
            "meta.two/classes/extra.bbclass",
            "ORDER .= \":extra\"\n",
        );

        let mut builder = CookerDataBuilder::new();
        builder
            .data
            .set_var("BBPATH", root.to_str().unwrap(), false)
            .unwrap();
        let data = builder.parse_configuration_files().unwrap();
        let read = |key| data.get_var(key, false, true, false).unwrap();

        assert_eq!(
            read("BBFILES")
                .unwrap()
                .split_whitespace()
                .map(PathBuf::from)
                .collect::<Vec<_>>(),
            [
                root.join("meta.one/recipes/*.bb"),
                root.join("meta.two/recipes/*.bb")
            ]
        );
        for (key, layer) in [
            ("FIRST_PATTERN", "meta.one"),
            ("SECOND_PATTERN", "meta.two"),
        ] {
            let escaped = regex::escape(root.join(layer).to_str().unwrap());
            assert_eq!(read(key), Some(format!("^{escaped}/")));
        }
        assert_eq!(read("LAYERDIR"), None);
        assert_eq!(read("LAYERDIR_RE"), None);
        assert_eq!(read("ORDER").as_deref(), Some("nearby:required:base:extra"));
        assert_eq!(read("CAPTURED").as_deref(), Some("nearby:required"));
        assert_eq!(
            data.get_var_flag_value("CAPTURED", "export", true, false)
                .unwrap(),
            Some(Value::Integer(1))
        );
        assert_eq!(
            data.get_var_flag_value("do_smoke", "task", true, false)
                .unwrap(),
            Some(Value::Integer(1))
        );
        assert_eq!(
            builder.data.get_var("ORDER", false, true, false).unwrap(),
            None
        );
    }

    #[test]
    fn a_missing_require_inside_an_optional_include_reports_its_source() {
        let fixture = tempfile::tempdir().unwrap();
        let root = fixture.path();
        write(root, "conf/main.conf", "include child.inc\n");
        write(root, "conf/child.inc", "require missing.inc\n");

        let error =
            parse_config_file(root.join("conf/main.conf"), &mut DataSmart::new()).unwrap_err();
        let message = format!("{error:#}");
        assert!(message.contains("conf/child.inc"), "{message}");
        assert!(
            message.contains("required file missing.inc not found"),
            "{message}"
        );
    }
}
