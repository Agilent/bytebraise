use crate::Value;
use crate::errors::DataSmartResult;
use crate::petgraph2::DataSmart;
use crate::variable_operation::NormalOperator;
use anyhow::{Context, bail};
use bytebraise_syntax::parser::parse_bitbake_from_str;
use bytebraise_syntax::syntax::ast::nodes::{Assignment, Root, RootItem};
use bytebraise_syntax::syntax::ast::{AstNode, AstToken};
use bytebraise_syntax::syntax::syntax_kind::SyntaxKind;

pub fn eval<D: AsRef<str>>(data: D) -> DataSmart {
    let data = data.as_ref();
    let parsed = parse_bitbake_from_str(data);

    tracing::trace!(?parsed, "Parsed metadata");

    let mut d = DataSmart::new();
    parsed.evaluate(&mut d).unwrap();
    d
}

pub trait Evaluate {
    fn evaluate(&self, d: &mut DataSmart) -> DataSmartResult<()>;
}

impl Evaluate for Root {
    fn evaluate(&self, d: &mut DataSmart) -> DataSmartResult<()> {
        for item in self.items() {
            item.evaluate(d)?;
        }

        Ok(())
    }
}

impl Evaluate for RootItem {
    fn evaluate(&self, d: &mut DataSmart) -> DataSmartResult<()> {
        match self {
            RootItem::Assignment(e) => e.evaluate(d),
            _ => bail!("unsupported metadata item: {}", self.syntax().text()),
        }
    }
}

impl Evaluate for Assignment {
    fn evaluate(&self, data: &mut DataSmart) -> DataSmartResult<()> {
        let ident = self.left();
        let key = ident.identifier().syntax().text().to_string();
        let mut rhs = self.right().value().to_string();
        let operator = self.op().syntax().kind();

        if let Some(flag) = ident.varflag() {
            return evaluate_flag_assignment(data, &key, flag.value(), operator, rhs);
        }

        let operator = match operator {
            SyntaxKind::Equals => NormalOperator::Assign,
            SyntaxKind::WeakEquals => NormalOperator::WeakDefault,
            SyntaxKind::DefaultEquals => NormalOperator::Default,
            SyntaxKind::EqualsDot => NormalOperator::EqualDot,
            SyntaxKind::DotEquals => NormalOperator::DotEqual,
            SyntaxKind::PlusEquals => NormalOperator::PlusEqual,
            SyntaxKind::EqualsPlus => NormalOperator::EqualPlus,
            SyntaxKind::ColonEquals => {
                rhs = data
                    .expand(&rhs)
                    .with_context(|| format!("expanding {key} for immediate assignment"))?;
                NormalOperator::Assign
            }
            _ => unreachable!(),
        };

        data.set_var_ex(key, rhs, true, operator)?;
        Ok(())
    }
}

fn evaluate_flag_assignment(
    data: &mut DataSmart,
    key: &str,
    flag: &str,
    operator: SyntaxKind,
    rhs: String,
) -> DataSmartResult<()> {
    let explicit_value = || data.get_var_flag_value(key, flag, false, true);
    let explicit_text = || -> DataSmartResult<String> {
        Ok(explicit_value()?
            .map(Value::into_metadata_text)
            .unwrap_or_default())
    };

    let value = match operator {
        SyntaxKind::Equals => rhs,
        SyntaxKind::WeakEquals => {
            data.set_var_flag_weak_default(key, flag, rhs);
            return Ok(());
        }
        SyntaxKind::DefaultEquals => {
            if explicit_value()?.is_some() {
                return Ok(());
            }
            rhs
        }
        SyntaxKind::PlusEquals => format!("{} {rhs}", explicit_text()?),
        SyntaxKind::EqualsPlus => format!("{rhs} {}", explicit_text()?),
        SyntaxKind::DotEquals => format!("{}{rhs}", explicit_text()?),
        SyntaxKind::EqualsDot => format!("{rhs}{}", explicit_text()?),
        SyntaxKind::ColonEquals => data.expand(rhs)?,
        _ => unreachable!(),
    };

    data.set_var_flag(key, flag, value);
    Ok(())
}
