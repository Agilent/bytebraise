use std::fs::File;
use std::io::Read;
use std::path::PathBuf;

use bytebraise_datasmart::errors::DataSmartResult;
use bytebraise_datasmart::evaluate::evaluate_assignments;
use bytebraise_datasmart::petgraph2::DataSmart;
use bytebraise_syntax::parser::parse_bitbake_from_str;
use clap::Parser;

use bytebraise_datasmart::get_var;

#[derive(Parser)]
struct Opts {
    file: PathBuf,
}

fn main() -> DataSmartResult<()> {
    let opts = Opts::parse();
    let mut data = String::new();

    File::open(opts.file)?.read_to_string(&mut data)?;

    let parsed = parse_bitbake_from_str(&data);

    println!("{:#?}", &parsed);

    let mut d = DataSmart::new();
    evaluate_assignments(&parsed, &mut d)?;
    println!("{d:#?}");

    let v = get_var!(&d, "BBLAYERS")?;
    dbg!(v);
    Ok(())
}
