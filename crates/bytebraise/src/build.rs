use bytebraise_datasmart::Value;
use bytebraise_datasmart::petgraph2::DataSmart;

pub fn add_task<T>(
    task: T,
    _before: Vec<String>,
    _after: Vec<String>,
    d: &mut DataSmart,
) -> anyhow::Result<()>
where
    T: ToString,
{
    let mut task = task.to_string();
    if !task.starts_with("do_") {
        task = "do_".to_string() + &task;
    }

    d.set_var_flag_value(&task, "task", Value::Integer(1));
    Ok(())
}
