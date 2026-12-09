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
    evaluate_assignments(&parsed, &mut d).unwrap();
    d
}

/// Apply the assignments in a parsed document in source order.
///
/// Encountering another kind of metadata item returns an error.
pub fn evaluate_assignments(root: &Root, data: &mut DataSmart) -> DataSmartResult<()> {
    for item in root.items() {
        match item {
            RootItem::Assignment(assignment) => evaluate_assignment(&assignment, data)?,
            _ => bail!("unsupported metadata item: {}", item.syntax().text()),
        }
    }

    Ok(())
}

/// Apply a single variable or flag assignment.
pub fn evaluate_assignment(assignment: &Assignment, data: &mut DataSmart) -> DataSmartResult<()> {
    let ident = assignment.left();
    let key = ident.identifier().syntax().text().to_string();
    let mut rhs = assignment.right().value().to_string();
    let operator = assignment.op().syntax().kind();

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
