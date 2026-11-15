use clap::{Parser, Subcommand};
use std::{
    env,
    error::Error,
    ffi::OsString,
    fs,
    io::{self, stdout},
    path::{Path, PathBuf},
};

use taco::{TestError, TestStats, check_call, run_tests};

// Command line
// Try to use subcommands, but default to "run" if no subcommand given.
//
// Possible subcommands:
// - run
// - check
// - format
// - lint?
// - interactive/repl?

#[derive(Parser, Debug)]
struct Args {
    script: Option<String>,

    #[command(subcommand)]
    command: Option<Command>,
}

#[derive(Subcommand, Debug)]
enum Command {
    Test,

    #[cfg(feature = "lsp")]
    Server,
}

fn main() -> Result<(), Box<dyn Error>> {
    let args = Args::parse();

    let result = if let Some(command) = args.command {
        match command {
            Command::Test => {
                testing_main(args.script)?;
                Ok(())
            }
            #[cfg(feature = "lsp")]
            Command::Server => {
                use taco::server::server_main;

                server_main()?;
                return Ok(());
            }
        }
    } else {
        let script = args.script.unwrap_or_else(|| "main.tc".to_string());

        let src = fs::read_to_string(script)?;
        check_call(&src, stdout())
    };

    if let Err(errors) = result {
        for err in errors {
            eprintln!("{err}");
        }
    }

    Ok(())
}

fn testing_main(arg: Option<String>) -> Result<(), io::Error> {
    let stats = if let Some(path) = arg {
        run_test_file(path.as_ref())?
    } else {
        let mut stats = TestStats::default();
        for entry in fs::read_dir("tests")? {
            let path = entry?.path();
            let s = path.as_os_str().to_str().expect("path to str");
            if path.is_file() && s.ends_with(".tc") {
                eprintln!("\nRunning {path:?}");
                stats.update(run_test_file(&path)?);
            }
        }

        stats
    };

    for err in &stats.errors {
        eprintln!();
        eprintln!("=== ERROR in {:?} ===", err.file_name);
        eprintln!("{}", err.error);
    }

    for err in &stats.failures {
        eprintln!();
        eprintln!("=== Failure: {} ===", err.test_name);
        eprintln!("{}", err.error);

        if !err.output.is_empty() {
            eprintln!();
            eprintln!("=== Captured output ===");
            eprintln!("{}", err.output);
            eprintln!();
        }
    }
    eprintln!();

    if stats.failures.is_empty() && stats.errors.is_empty() {
        eprintln!("All {} tests passed!", stats.succeeded);
    } else {
        eprintln!(
            "Test results: {} succeeded, {} failed, {} errors",
            stats.succeeded,
            stats.failures.len(),
            stats.errors.len()
        );
    }

    Ok(())
}

fn run_test_file(path: &Path) -> io::Result<TestStats> {
    let (dir, file) = split_path(path)?;
    let cwd = env::current_dir()?;
    env::set_current_dir(dir)?;
    let src = fs::read_to_string(file)?;

    let test_stats = match run_tests(&src) {
        Ok(stats) => stats,
        Err(err) => {
            let mut stats = TestStats::default();
            for err in err {
                eprintln!("{err}");
                stats.errors.push(TestError {
                    file_name: path.into(),
                    error: err.to_string(),
                });
            }
            stats
        }
    };

    env::set_current_dir(cwd)?;

    Ok(test_stats)
}

fn split_path(p: &Path) -> io::Result<(PathBuf, OsString)> {
    let a = std::path::absolute(p)?;
    let p = a.parent().expect("non-root path").to_owned();
    let f = a.iter().next_back().expect("non-empty path").to_owned();

    Ok((p, f))
}
