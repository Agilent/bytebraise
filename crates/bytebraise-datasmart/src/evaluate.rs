use crate::errors::DataSmartResult;
use crate::macros::{set_var, set_var_ex};
use crate::petgraph2::DataSmart;
use crate::variable_operation::NormalOperator;
use bytebraise_syntax::parser::parse_bitbake_from_str;
use bytebraise_syntax::syntax::ast::AstToken;
use bytebraise_syntax::syntax::ast::nodes::{Assignment, Root, RootItem};
use bytebraise_syntax::syntax::syntax_kind::SyntaxKind;

pub fn eval<D: AsRef<str>>(data: D) -> DataSmart {
    let data = data.as_ref();
    let parsed = parse_bitbake_from_str(data);

    println!("{:#?}", parsed);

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
            _ => unimplemented!("{:?}", self),
        }
    }
}

impl Evaluate for Assignment {
    fn evaluate(&self, d: &mut DataSmart) -> DataSmartResult<()> {
        evaluate_assignment_expression(d, self, false)
    }
}

fn evaluate_assignment_expression(
    data: &mut DataSmart,
    expr: &Assignment,
    is_exported: bool,
) -> DataSmartResult<()> {
    let ident = expr.left();
    let key = ident.identifier().syntax().text().to_string();
    let assigned_value = expr.right().value().to_string();

    if is_exported {
        unimplemented!();
        // TODO literal 1, not string "1"
        // data.set_var_flag(&key, "export", "1")?;
    }

    if let Some(flag) = ident.varflag() {
        return evaluate_flag_assignment(
            data,
            &key,
            flag.value(),
            expr.op().syntax().kind(),
            assigned_value,
        );
    }

    match expr.op().syntax().kind() {
        SyntaxKind::Equals => {
            set_var!(data, key, assigned_value, parsing = true)?;
        }
        SyntaxKind::WeakEquals => {
            set_var_ex!(
                data,
                key,
                assigned_value,
                operator = NormalOperator::WeakDefault,
                parsing = true
            )?;
        }
        SyntaxKind::DefaultEquals => {
            set_var_ex!(
                data,
                key,
                assigned_value,
                operator = NormalOperator::Default,
                parsing = true
            )?;
        }
        SyntaxKind::EqualsDot => {
            set_var_ex!(
                data,
                key,
                assigned_value,
                operator = NormalOperator::EqualDot,
                parsing = true
            )?;
        }
        SyntaxKind::DotEquals => {
            set_var_ex!(
                data,
                key,
                assigned_value,
                operator = NormalOperator::DotEqual,
                parsing = true
            )?;
        }
        SyntaxKind::PlusEquals => {
            set_var_ex!(
                data,
                key,
                assigned_value,
                operator = NormalOperator::PlusEqual,
                parsing = true
            )?;
        }
        SyntaxKind::EqualsPlus => {
            set_var_ex!(
                data,
                key,
                assigned_value,
                operator = NormalOperator::EqualPlus,
                parsing = true
            )?;
        }
        SyntaxKind::ColonEquals => {
            unimplemented!("TODO :=");
            //let current_value = data.get_var(&key);
            //data.set_var(key, current_value);
        }
        _ => unreachable!(),
    };

    Ok(())
}

fn evaluate_flag_assignment(
    data: &mut DataSmart,
    key: &str,
    flag: &str,
    operator: SyntaxKind,
    rhs: String,
) -> DataSmartResult<()> {
    let explicit_value = || data.get_var_flag(key, flag, false, true);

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
        SyntaxKind::PlusEquals => format!("{} {rhs}", explicit_value()?.unwrap_or_default()),
        SyntaxKind::EqualsPlus => format!("{rhs} {}", explicit_value()?.unwrap_or_default()),
        SyntaxKind::DotEquals => format!("{}{rhs}", explicit_value()?.unwrap_or_default()),
        SyntaxKind::EqualsDot => format!("{rhs}{}", explicit_value()?.unwrap_or_default()),
        SyntaxKind::ColonEquals => data.expand(rhs)?,
        _ => unreachable!(),
    };

    data.set_var_flag(key, flag, value);
    Ok(())
}
