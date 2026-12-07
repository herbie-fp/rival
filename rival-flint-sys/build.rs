//! Compiles the FLINT sources in `flint` into a static library.
use std::env;
use std::fs;
use std::path::Path;
use std::process::Command;

fn run(command: &mut Command) {
    let status = command
        .status()
        .unwrap_or_else(|error| panic!("{command:?} did not start: {error}"));
    assert!(status.success(), "{command:?} failed");
}

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=flint");

    // A plain clone leaves the submodule empty.
    if !Path::new("flint/configure.ac").exists() {
        run(Command::new("git").args(["submodule", "update", "--init", "flint"]));
    }

    // FLINT builds inside its source tree, so build a copy.
    let out = env::var("OUT_DIR").unwrap();
    let build = Path::new(&out).join("flint");
    let _ = fs::remove_dir_all(&build);
    run(Command::new("cp").args(["-R", "flint"]).arg(&out));

    let gmp = env::var("DEP_GMP_OUT_DIR").unwrap();
    run(Command::new("sh").current_dir(&build).arg("bootstrap.sh"));
    // The static library is linked into a shared one, so its objects must be
    // position independent. FLINT only does that for shared builds.
    run(Command::new("sh")
        .current_dir(&build)
        .env("CPPFLAGS", "-fPIC")
        .arg("configure")
        .arg("--disable-shared")
        .arg(format!("--with-gmp={gmp}"))
        .arg(format!("--with-mpfr={gmp}")));
    run(Command::new("make")
        .current_dir(&build)
        .env("MAKEFLAGS", env::var("CARGO_MAKEFLAGS").unwrap()));

    println!("cargo:rustc-link-search=native={}", build.display());
    println!("cargo:rustc-link-lib=static=flint");
}
