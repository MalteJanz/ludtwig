use std::fs;
use std::path::{PathBuf, absolute};
use std::process::{self, Command};
use std::time::{SystemTime, UNIX_EPOCH};

struct TestDir(PathBuf);

impl TestDir {
    fn new(name: &str) -> Self {
        let nonce = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let path = absolute(env!("CARGO_TARGET_TMPDIR"))
            .unwrap()
            .join(format!("include-{name}-{}-{nonce}", process::id()));
        fs::create_dir(&path).unwrap();
        let dir = Self(path);
        fs::create_dir(dir.project()).unwrap();
        dir
    }

    fn project(&self) -> PathBuf {
        self.0.join("project")
    }

    fn cli(&self) -> Command {
        let mut command = Command::new(env!("CARGO_BIN_EXE_ludtwig"));
        command
            .current_dir(self.project())
            .env_clear()
            .arg("-c")
            .arg(self.project().join("ludtwig-config.toml"))
            .arg("example.html.twig");
        command
    }
}

impl Drop for TestDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn assert_clean(command: &mut Command) {
    let output = command.output().unwrap();
    assert!(output.status.success(), "{output:?}");
    assert!(
        String::from_utf8_lossy(&output.stdout)
            .contains("Files scanned: 1, Errors: 0, Warnings: 0"),
        "{output:?}"
    );
    assert!(output.stderr.is_empty(), "{output:?}");
}

#[test]
fn shopware_include_fix_requires_opt_in() {
    let dir = TestDir::new("config");
    let file = dir.project().join("example.html.twig");
    let source = "{% include 'header.html.twig' with {name: user} only %}\n{{ include('footer.html.twig') }}\n";
    fs::write(&file, source).unwrap();

    // A relative config path would let Figment find this ancestor's opt-in.
    let ancestor_config = dir.0.join("ludtwig-config.toml");
    fs::write(
        &ancestor_config,
        format!(
            "version = \"{}\"\n[general]\nactive-rules = [\"twig-prefer-shopware-include\"]\n",
            env!("CARGO_PKG_VERSION")
        ),
    )
    .unwrap();
    assert_clean(&mut dir.cli());
    assert_clean(dir.cli().arg("--fix"));
    assert_eq!(fs::read_to_string(&file).unwrap(), source);

    fs::rename(ancestor_config, dir.project().join("ludtwig-config.toml")).unwrap();
    let expected = source.replacen("{% include", "{% sw_include", 1);
    for _ in 0..2 {
        assert_clean(dir.cli().arg("--fix"));
        assert_eq!(fs::read_to_string(&file).unwrap(), expected);
    }
}

#[test]
fn env_opt_in_respects_ignores_and_whitespace_control() {
    let dir = TestDir::new("env");
    let file = dir.project().join("example.html.twig");
    let source = concat!(
        "{# ludtwig-ignore twig-prefer-shopware-include #}{% include 'ignored' %}\n",
        "{% verbatim %}<b>{% include 'literal' %}</b>{% endverbatim %}\n",
        "{% verbatim %}{#{% endverbatim %}{% verbatim %}#}{% include 'x' %}{% endverbatim %}\n",
        "{% verbatim %}{{ '{% endverbatim %}{% verbatim %}' }}{% include 'x' %}{% endverbatim %}\n",
        "<!-- <!-- {{ '{% verbatim %}' }} -->",
        "{%- include  template ignore missing with {name: 'include'} only -%}\n",
        "{%~ include\n    'detail.html.twig' with {name: user}\n~%}\n",
        "{% sw_include 'existing' %}{{ include('footer') }}\n",
    );
    fs::write(&file, source).unwrap();

    let mut cli = dir.cli();
    cli.env(
        "LUDTWIG_GENERAL__ACTIVE_RULES",
        r#"["twig-prefer-shopware-include"]"#,
    );
    let lint = cli.output().unwrap();
    assert_eq!(lint.status.code(), Some(1), "{lint:?}");
    let diagnostics = String::from_utf8_lossy(&lint.stderr);
    assert_eq!(
        diagnostics
            .matches("warning[twig-prefer-shopware-include]")
            .count(),
        2,
        "{lint:?}"
    );
    assert_eq!(fs::read_to_string(&file).unwrap(), source);

    cli.arg("--fix");
    let expected = source
        .replace("{%- include", "{%- sw_include")
        .replace("{%~ include", "{%~ sw_include");
    for _ in 0..2 {
        assert_clean(&mut cli);
        assert_eq!(fs::read_to_string(&file).unwrap(), expected);
    }
}
