use std::{
    fs,
    path::PathBuf,
    process::{Command, Output},
    sync::atomic::{AtomicUsize, Ordering},
};

static NEXT: AtomicUsize = AtomicUsize::new(0);

struct Project(PathBuf);

impl Project {
    fn new(source: &str) -> Self {
        let path = std::env::temp_dir().join(format!(
            "roopl-llvm-test-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        fs::write(path.join("main.rp"), source).unwrap();
        Self(path)
    }

    fn compile(&self, args: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_rooplc"))
            .current_dir(&self.0)
            .arg("main.rp")
            .args(args)
            .output()
            .unwrap()
    }

    fn run(&self) -> Output {
        let compiled = self.compile(&["--emit-llvm", "main.ll"]);
        assert!(
            compiled.status.success(),
            "{}",
            String::from_utf8_lossy(&compiled.stderr)
        );
        // Native execution checks lowering semantics on both ARM and x86 hosts.
        let linked = Command::new("clang")
            .current_dir(&self.0)
            .args(["-x", "ir", "main.ll", "-o", "program"])
            .output()
            .expect("LLVM backend integration tests require clang");
        assert!(
            linked.status.success(),
            "{}",
            String::from_utf8_lossy(&linked.stderr)
        );
        Command::new(self.0.join("program")).output().unwrap()
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn imports_recursion_and_mutable_loops_execute() {
    let project = Project::new(
        r#"
        import Math;
        class Main {
            static main(): int {
                int total = 0;
                for (int i = 0; i<=6; i=i+1) {
                    total = total + Math.fib(i);
                }
                return total;
            }
        }
    "#,
    );
    fs::write(
        project.0.join("Math.rp"),
        r#"
        class Math {
            static fib(n: int): int {
                if (n<2) return n;
                return fib(n-1) + fib(n-2);
            }
        }
    "#,
    )
    .unwrap();
    assert_eq!(project.run().status.code(), Some(20));
}

#[test]
fn booleans_short_circuit_and_scopes_execute() {
    let project = Project::new(
        r#"
        class Main {
            static main(): int {
                boolean safe = false&&(10/0>1);
                boolean yes = true||(10/0>1);
                int result = 42;
                { int result = 7; result = result + 1; }
                if (!safe&&yes) return result;
                return 0;
            }
        }
    "#,
    );
    assert_eq!(project.run().status.code(), Some(42));
}

#[test]
fn floating_point_promotion_and_void_calls_execute() {
    let project = Project::new(
        r#"
        class Main {
            static nothing(): void { return; }
            static main(): int {
                Main.nothing();
                float value = 2.5 + 3;
                if (value==5.5) return 42;
                return 0;
            }
        }
    "#,
    );
    assert_eq!(project.run().status.code(), Some(42));
}

#[test]
fn invalid_or_unsupported_programs_fail_without_an_artifact() {
    for (source, expected) in [
        (
            "class Main { static main(): int { return true; } }",
            "LLVM type mismatch",
        ),
        (
            "class Main { static main(): int { int x=1; } }",
            "not every path returns",
        ),
        (
            "class Main { main(): int { return 0; } }",
            "requires static methods",
        ),
        (
            "class A {} class Main < A { static main(): int { return 0; } }",
            "does not support inheritance",
        ),
        (
            "class Main { static main(): int { int x; return x; } }",
            "requires an initializer",
        ),
        (
            "class Main { static main(): int { return missing; } }",
            "UndefinedVariable",
        ),
    ] {
        let project = Project::new(source);
        let result = project.compile(&["--emit-llvm", "main.ll"]);
        assert!(!result.status.success(), "unexpectedly accepted: {source}");
        assert!(
            String::from_utf8_lossy(&result.stderr).contains(expected),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
        assert!(!project.0.join("main.ll").exists());
    }
}

#[test]
fn invalid_integer_division_traps() {
    for expression in ["10/0", "(-9223372036854775807-1)/-1"] {
        let project = Project::new(&format!(
            "class Main {{ static main(): int {{ return {expression}; }} }}"
        ));
        assert!(!project.run().status.success());
    }
}

#[test]
fn x86_output_assembles_to_an_x86_object() {
    let project = Project::new("class Main { static main(): int { return 6*7; } }");
    let result = project.compile(&["--emit-llvm", "main.ll", "--emit-x86", "main.s"]);
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let target = if cfg!(target_os = "macos") {
        "x86_64-apple-macosx11.0"
    } else if cfg!(target_os = "windows") {
        "x86_64-pc-windows-msvc"
    } else {
        "x86_64-unknown-linux-gnu"
    };
    let result = Command::new("clang")
        .current_dir(&project.0)
        .args(["-target", target, "-c", "main.s", "-o", "main.o"])
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    let result = Command::new("file")
        .arg(project.0.join("main.o"))
        .output()
        .unwrap();
    let description = String::from_utf8_lossy(&result.stdout);
    assert!(
        description.contains("x86_64") || description.contains("x86-64"),
        "{description}"
    );
}
