use crate::{build, utils::which};
use anyhow::{Context, bail};
use bytebraise_datasmart::Value;
use bytebraise_datasmart::errors::DataSmartResult;
use bytebraise_datasmart::evaluate::evaluate_assignment;
use bytebraise_datasmart::petgraph2::DataSmart;
#[cfg(feature = "python")]
use bytebraise_datasmart::python::compile_function;
use bytebraise_syntax::parser::try_parse_bitbake_from_str;
use bytebraise_syntax::syntax::ast::nodes::{
    Assignment, Directive, PythonDef, Root, RootItem, Task,
};
use bytebraise_syntax::syntax::ast::{AstNode, AstToken};
use std::fs;
use std::path::{Path, PathBuf};

pub fn parse_config_file(file: impl AsRef<Path>, data: &mut DataSmart) -> DataSmartResult<()> {
    let mut metadata = Metadata::new(data);
    let file = metadata.resolve_file(file.as_ref())?;
    metadata.evaluate_file(file)
}

pub fn inherit(class: impl AsRef<Path>, data: &mut DataSmart) -> DataSmartResult<()> {
    Metadata::new(data).inherit(class.as_ref())
}

pub trait Evaluate {
    fn evaluate(&self, data: &mut DataSmart) -> DataSmartResult<()>;
}

impl Evaluate for Root {
    fn evaluate(&self, data: &mut DataSmart) -> DataSmartResult<()> {
        Metadata::new(data).evaluate_root(self)
    }
}

impl Evaluate for RootItem {
    fn evaluate(&self, data: &mut DataSmart) -> DataSmartResult<()> {
        Metadata::new(data).evaluate_item(self)
    }
}

impl Evaluate for Directive {
    fn evaluate(&self, data: &mut DataSmart) -> DataSmartResult<()> {
        Metadata::new(data).evaluate_directive(self)
    }
}

impl Evaluate for Assignment {
    fn evaluate(&self, data: &mut DataSmart) -> DataSmartResult<()> {
        evaluate_assignment(self, data)
    }
}

impl Evaluate for Task {
    fn evaluate(&self, data: &mut DataSmart) -> DataSmartResult<()> {
        let name = self.name_or_anonymous();
        if self.is_python() {
            data.set_var_flag(&name, "python", "1");
        } else {
            data.del_var_flag(&name, "python");
        }

        if self.is_fakeroot() {
            data.set_var_flag(&name, "fakeroot", "1");
        } else {
            data.del_var_flag(&name, "fakeroot");
        }

        data.set_var_flag(&name, "func", "1");
        data.set_var(name, self.body().syntax().text().to_string(), true)?;
        Ok(())
    }
}

impl Evaluate for PythonDef {
    fn evaluate(&self, data: &mut DataSmart) -> DataSmartResult<()> {
        let name = self.function_name().syntax().to_string();
        let body = self.syntax().text().to_string();

        #[cfg(feature = "python")]
        compile_function(&name, &body)?;

        data.set_var_flag(&name, "func", "1");
        data.set_var_flag(&name, "python", "1");
        data.set_var(name, body, true)?;
        Ok(())
    }
}

struct Metadata<'a> {
    data: &'a mut DataSmart,
    files: Vec<PathBuf>,
}

impl<'a> Metadata<'a> {
    fn new(data: &'a mut DataSmart) -> Self {
        Self {
            data,
            files: Vec::new(),
        }
    }

    fn evaluate_root(&mut self, root: &Root) -> DataSmartResult<()> {
        if self.data.get_var("TOPDIR", false, true, false)?.is_none() {
            let topdir = std::env::current_dir()?;
            let topdir = topdir.to_str().context("TOPDIR is not UTF-8")?;
            self.data.set_var("TOPDIR", topdir, false)?;
        }

        for item in root.items() {
            self.evaluate_item(&item)?;
        }
        Ok(())
    }

    fn evaluate_item(&mut self, item: &RootItem) -> DataSmartResult<()> {
        match item {
            RootItem::Assignment(item) => item.evaluate(self.data),
            RootItem::Directive(item) => self.evaluate_directive(item),
            RootItem::PythonDef(item) => item.evaluate(self.data),
            RootItem::Task(item) => item.evaluate(self.data),
            _ => bail!("unsupported metadata item: {}", item.syntax().text()),
        }
    }

    fn evaluate_directive(&mut self, directive: &Directive) -> DataSmartResult<()> {
        match directive {
            Directive::Export(export) => {
                let assignment = export.assignment();
                let var = assignment
                    .as_ref()
                    .map_or_else(|| export.var(), Assignment::left);
                if var.varflag().is_some() {
                    bail!("cannot export a variable flag");
                }

                let name = var.identifier().syntax().text().to_string();
                self.data
                    .set_var_flag_value(&name, "export", Value::Integer(1));
                if let Some(assignment) = assignment {
                    assignment.evaluate(self.data)?;
                }
            }
            Directive::Include(include) => self.include(include.value().text(), false)?,
            Directive::Require(require) => self.include(require.value().text(), true)?,
            Directive::Inherit(inherit) => {
                let classes = self.data.expand(inherit.value().text())?;
                for class in classes.split_whitespace() {
                    self.inherit(Path::new(class))?;
                }
            }
            Directive::AddTask(task) => build::add_task(
                task.task_name().syntax().text(),
                task.before_names(),
                task.after_names(),
                self.data,
            )?,
            Directive::ExportFunctions(_) | Directive::AddHandler(_) => {}
            _ => bail!("unsupported directive: {}", directive.syntax().text()),
        }
        Ok(())
    }

    fn evaluate_file(&mut self, file: PathBuf) -> DataSmartResult<()> {
        let file = file
            .canonicalize()
            .with_context(|| format!("resolving metadata file {}", file.display()))?;
        if self.files.contains(&file) {
            bail!("recursive inclusion of {}", file.display());
        }

        let source = fs::read_to_string(&file)
            .with_context(|| format!("reading metadata file {}", file.display()))?;
        let root = try_parse_bitbake_from_str(&source)
            .with_context(|| format!("parsing metadata file {}", file.display()))?;

        self.files.push(file);
        let result = self.evaluate_root(&root);
        let file = self.files.pop().unwrap();
        result.with_context(|| format!("evaluating metadata file {}", file.display()))
    }

    fn include(&mut self, expression: &str, required: bool) -> DataSmartResult<()> {
        let files = self.data.expand(expression)?;
        for file in files.split_whitespace().map(Path::new) {
            let path = if file.is_absolute() {
                file.try_exists()?.then(|| file.to_path_buf())
            } else {
                let parent = self.files.last().and_then(|source| source.parent());
                let nearby = parent
                    .map(|parent| parent.join(file))
                    .filter(|path| path.exists());
                match nearby {
                    Some(path) => Some(path),
                    None => which(self.bbpath()?, file, false, false)?,
                }
            };

            if let Some(path) = path {
                self.evaluate_file(path)?;
            } else if required {
                bail!("required file {} not found", file.display());
            }
        }
        Ok(())
    }

    fn inherit(&mut self, class: &Path) -> DataSmartResult<()> {
        let mut file = class.to_path_buf();
        if !file.is_absolute() && file.components().count() == 1 {
            file.set_extension("bbclass");
            file = Path::new("classes").join(file);
        }

        let file = self
            .resolve_file(&file)
            .with_context(|| format!("finding class {}", class.display()))?;
        self.evaluate_file(file)
    }

    fn resolve_file(&self, file: &Path) -> DataSmartResult<PathBuf> {
        if file.is_absolute() {
            return Ok(file.to_path_buf());
        }

        let bbpath = self.bbpath()?;
        which(&bbpath, file, false, false)?
            .with_context(|| format!("{} not found in BBPATH ({bbpath})", file.display()))
    }

    fn bbpath(&self) -> DataSmartResult<String> {
        Ok(self
            .data
            .get_var("BBPATH", false, true, false)?
            .unwrap_or_default())
    }
}

#[cfg(all(test, feature = "python"))]
#[test]
fn metadata_python_definitions_read_the_new_datastore() {
    let metadata = try_parse_bitbake_from_str(
        r#"
def bytebraise_migration_helper(d):
    return d.getVar("SOURCE")

SOURCE = "loaded"
RESULT := "${@bytebraise_migration_helper(d)}"
SOURCE = "changed"
"#,
    )
    .unwrap();
    let mut data = DataSmart::new();
    metadata.evaluate(&mut data).unwrap();
    assert_eq!(
        data.get_var("RESULT", false, true, false)
            .unwrap()
            .as_deref(),
        Some("loaded")
    );
}
