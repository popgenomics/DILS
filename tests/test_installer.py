from pathlib import Path
import os
import shutil
import subprocess
import tempfile
import unittest


REPO = Path(__file__).resolve().parents[1]


class InstallerTests(unittest.TestCase):
    def setUp(self):
        root = Path(self.enterContext(tempfile.TemporaryDirectory()))
        self.checkout = root / "DILS"
        self.checkout.mkdir()
        shutil.copy2(REPO / "install.sh", self.checkout)
        shutil.copytree(REPO / "scripts", self.checkout / "scripts")
        (self.checkout / "bin").symlink_to(REPO / "bin")
        (self.checkout / "envs").symlink_to(REPO / "envs")
        self.runtime = self.checkout / ".dils-runtime"
        self.shims = root / "shims"
        self.shims.mkdir()
        self.put_script(self.shims / "df", "printf 'disk 0 0 9999999 0 /\n'")
        self.env = {**os.environ, "PATH": f"{self.shims}:{os.environ['PATH']}"}
        self.put_script(self.shims / "curl", "exit 7")

    def put_script(self, path, text):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("#!/bin/bash\nset -euo pipefail\n" + text + "\n")
        path.chmod(0o755)

    def install(self, command=("bash", "install.sh")):
        return subprocess.run(
            command, cwd=self.checkout, env=self.env,
            capture_output=True, text=True, timeout=20,
        )

    def test_wrong_platform_low_space_download_and_bad_checksum(self):
        self.put_script(self.shims / "uname", 'if [[ $1 == -s ]]; then echo Linux; else echo aarch64; fi')
        result = self.install()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("requires 64-bit Linux", result.stderr)
        (self.shims / "uname").unlink()

        self.put_script(self.shims / "df", "printf 'disk 0 0 1000 0 /\n'")
        result = self.install()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("6 GiB free", result.stderr)
        self.put_script(self.shims / "df", "printf 'disk 0 0 9999999 0 /\n'")

        result = self.install()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Could not download", result.stderr)
        self.put_script(
            self.shims / "curl",
            'while [[ $1 != --output ]]; do shift; done; printf "invalid archive" > "$2"',
        )
        result = self.install()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("failed its SHA-256 check", result.stderr)
        self.assertFalse((self.runtime / "environment.ready").exists())
        self.assertEqual(list(self.runtime.glob("install.*")), [self.runtime / "install.lock"])

    def test_never_replaces_unmanaged_environment(self):
        env = self.runtime / "mamba" / "envs" / "dils"
        env.mkdir(parents=True)
        (env / "keep").touch()
        result = self.install()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("outside this installation", result.stderr)
        self.assertTrue((env / "keep").exists())

    def test_interrupted_install_can_resume_and_completed_install_is_reused(self):
        self.env["DILS_INSTALL_TEST_LOG"] = str(self.checkout / "component-builds")
        self.put_script(self.runtime / "pypy3.12-v8.1.1-linux64" / "bin" / "pypy3", "echo PyPy")
        self.put_script(
            self.runtime / "bin" / "micromamba",
            '''
while [[ $1 != --prefix ]]; do shift; done
target=$2
[[ ! -e $target ]]
mkdir -p "$target/bin"
echo create >> "$DILS_INSTALL_TEST_LOG"
if [[ $(wc -l < "$DILS_INSTALL_TEST_LOG") -eq 1 ]]; then exit 23; fi
for program in python snakemake streamlit; do
    printf '#!/bin/sh\necho %s\n' "$program" > "$target/bin/$program"
    chmod +x "$target/bin/$program"
done
cat > "$target/bin/Rscript" <<'R_CHECK'
#!/bin/bash
[[ $1 == --vanilla && $2 == -e && $3 == *requireNamespace* && $3 == *MASS* ]]
R_CHECK
chmod +x "$target/bin/Rscript"
''',
        )
        first = self.install()
        self.assertEqual(first.returncode, 23, first.stderr)
        self.assertTrue((self.runtime / "environment.building").is_file())
        self.assertFalse((self.runtime / "environment.ready").exists())
        second = self.install()
        self.assertEqual(second.returncode, 0, second.stderr)
        self.assertIn("interrupted environment", second.stdout)
        self.assertTrue((self.runtime / "environment.ready").is_file())
        self.assertFalse((self.runtime / "environment.building").exists())
        self.assertTrue((self.runtime / "bin" / "pypy").is_symlink())
        third = self.install(("zsh", "-f", "-c", "bash install.sh")) if shutil.which("zsh") else self.install()
        self.assertEqual(third.returncode, 0, third.stderr)
        self.assertEqual((self.checkout / "component-builds").read_text().splitlines(), ["create", "create"])
