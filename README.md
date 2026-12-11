# bytebraise
This project is a proof-of-concept experiment to see how much of [BitBake](https://github.com/openembedded/bitbake) can be implemented in Rust.

## Status
This is very early code and still somewhat a testbed for ideas.

## What is implemented
* Lexer and parser for the BitBake language, backed by [Rowan](https://github.com/rust-analyzer/rowan)
* A partial implementation of [`DataSmart`](https://github.com/openembedded/bitbake/blob/master/lib/bb/data_smart.py) in `bytebraise-datasmart`, with colon overrides, varflags, and dependency-based expansion caching. Variable history remains unimplemented.
* Optional inline Python expansion and Python function definitions, enabled by the `python` feature.
  Inline `${@...}` expressions receive a read-only `d` without mutation methods such as `d.setVar()`.

## FAQ
**Q:** Do you intend to replace BitBake?<br/>
**A:** Definitely not.

**Q:** Then why build this?<br/>
**A:** Mostly just to see if it's possible and as an exercise to learn Rust. I also wanted a deeper understanding of BitBake, and what better way to get that than by reimplementing it?

**Q:** What could it be used for?<br/>
**A:** Right now, not much. Eventually, it could be useful for linters and formatters. What's especially nice about Rust is that you can build statically-linked executables and thus avoid the [nightmare](https://xkcd.com/1987/) of distributing Python applications. Do however note that it's not currently feasible to statically-link applications using bytebraise's optional `python` support, due to [this issue](https://github.com/PyO3/pyo3/issues/416).


## Differential DataSmart tests

With Git, Bash, Python 3.10 or newer, and cargo-nextest 0.9.98 or newer
installed, run this command from the repository root.

```sh
cargo nextest run --profile differential --run-ignored only
```

The profile runs `scripts/clone-bitbake.sh` before the differential tests.
The helper clones the pinned BitBake revision into `target/bitbake` on the
first run and reuses it thereafter. Set `BITBAKE_SOURCE` to an existing
clone to set up offline.

With plain Cargo, run `./scripts/clone-bitbake.sh` before
`cargo test -p bytebraise-datasmart --test differential -- --ignored`.

The tests compare assignment syntax, raw and expanded values and flags,
and sequences of datastore reads and writes against BitBake. Compatibility
differences fail the test and Proptest prints a minimized case. It saves
failing seeds under `target/` for replay. Set `PROPTEST_CASES` to change
the number of generated cases or `PROPTEST_DISABLE_FAILURE_PERSISTENCE=1`
to generate fresh cases without replaying saved failures.

## License
bytebraise is licensed under the GNU General Public License version 2.0. See LICENSE.GPL-2.0-only for further details.

Portions of this work have been derived from [Rust Analyzer](https://github.com/rust-analyzer/rust-analyzer), which is MIT
licensed. Those derived portions are clearly marked at the top of the files. The MIT license is included (LICENSE.MIT)
for your reference.

## Disclaimer
This is not an official Agilent product. No support is implied.
