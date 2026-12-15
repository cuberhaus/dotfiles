import contextlib
import importlib.util
import io
import os
import pathlib
import subprocess
import sys
import tempfile
import unittest
from unittest import mock


REPO_ROOT = pathlib.Path(__file__).resolve().parents[1]
AUDIT_PATH = REPO_ROOT / ".local" / "scripts" / "audit_installation.py"
CONFIG_LIFECYCLE_PATH = REPO_ROOT / ".local" / "scripts" / "config_lifecycle.py"


def load_audit_module():
    spec = importlib.util.spec_from_file_location("audit_installation", AUDIT_PATH)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def load_config_lifecycle_module():
    spec = importlib.util.spec_from_file_location("config_lifecycle", CONFIG_LIFECYCLE_PATH)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


class InstallationAuditContractTests(unittest.TestCase):
    def test_config_lifecycle_diffs_only_managed_existing_targets(self):
        lifecycle = load_config_lifecycle_module()
        import tempfile

        with tempfile.TemporaryDirectory() as root:
            root_path = pathlib.Path(root)
            repo = root_path / "repo"
            home = root_path / "home"
            repo.mkdir()
            home.mkdir()
            (repo / ".stow-local-ignore").write_text("^/README.*\n", encoding="utf-8")
            (repo / ".zshenv").write_text("repo\n", encoding="utf-8")
            (home / ".zshenv").write_text("home\n", encoding="utf-8")
            (repo / "README.md").write_text("repo docs\n", encoding="utf-8")
            (home / "README.md").write_text("home docs\n", encoding="utf-8")

            differences = lifecycle.managed_differences(
                repo, home, [pathlib.Path(".zshenv"), pathlib.Path("README.md")]
            )

        self.assertEqual(len(differences), 1)
        self.assertIn("home/.zshenv", differences[0])

    def test_make_exposes_config_and_maintenance_observability(self):
        makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
        for target in (
            "config-status:",
            "config-diff:",
            "config-import:",
            "maintenance-status:",
            "maintenance-logs:",
            "maintenance-digest:",
        ):
            self.assertIn(target, makefile)
        self.assertIn("gitleaks.sh", makefile)

    def test_deep_audit_covers_environment_git_shell_editors_and_fonts(self):
        audit = load_audit_module()
        expected_paths = audit.expected_shell_paths(pathlib.Path("/mock/user"))

        self.assertEqual(
            expected_paths,
            (
                pathlib.Path("/mock/user/.local/bin"),
                pathlib.Path("/mock/user/.local/scripts/bin"),
            ),
        )
        source = AUDIT_PATH.read_text(encoding="utf-8")
        for function in (
            "audit_shell_configuration",
            "audit_environment",
            "audit_git_configuration",
            "audit_editors_and_fonts",
        ):
            self.assertIn(f"{function}(", source)

        makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn('doctor.sh "$(PROFILE)"', makefile)

    def test_guarded_app_restore_is_preview_first_and_bootstrap_integrated(self):
        makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
        restore = (REPO_ROOT / ".local" / "scripts" / "restore-app-data").read_text(
            encoding="utf-8"
        )

        self.assertIn("restore-app:", makefile)
        self.assertIn("restore-apps:", makefile)
        self.assertEqual(makefile.count("restore-apps\n"), 6)
        for app in ("thunderbird", "calibre", "anki"):
            self.assertIn(f"{app})", restore)
        for guard in ("rclone listremotes", "command -v pgrep", "rclone lsf", "--dry-run", "--filter-from"):
            self.assertIn(guard, restore)
        self.assertIn("drive:05 Sistema/rcloneBackups/Thunderbird", restore)
        self.assertIn("drive:05 Sistema/rcloneBackups/Anki", restore)
        self.assertIn("drive:05 Sistema/rcloneBackups/Calibre Library", restore)
        self.assertTrue((REPO_ROOT / ".config" / "rclone" / "thunderbird-filters.txt").is_file())
        self.assertTrue((REPO_ROOT / ".config" / "rclone" / "anki-filters.txt").is_file())
        self.assertTrue((REPO_ROOT / ".config" / "rclone" / "calibre-filters.txt").is_file())

    def test_make_exposes_allowlisted_repair_target(self):
        makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
        repair = (REPO_ROOT / ".local" / "scripts" / "repair-installation").read_text(
            encoding="utf-8"
        )

        self.assertIn("repair:", makefile)
        self.assertIn('repair-installation "$(REPAIR)" "$(PROFILE)"', makefile)
        for step in (
            "config",
            "aliases",
            "environment",
            "vim",
            "automations",
            "keyboard",
            "ide-repos",
        ):
            self.assertIn(step, repair)

    def test_unattended_bootstrap_choices_are_deterministic(self):
        makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
        source = (
            REPO_ROOT / ".local" / "scripts" / "bootstrap" / "base_functions"
        ).read_text(encoding="utf-8")

        self.assertIn("BOOTSTRAP_ARGS ?= --unattended", makefile.splitlines())
        for option in ("--unattended)", "--high-dpi=yes|--high-dpi=no)"):
            self.assertIn(option, source)
        self.assertIn("HIGH_DPI=false", source)

    def test_bootstrap_derives_one_time_setup_from_machine_state(self):
        bootstrap_dir = REPO_ROOT / ".local" / "scripts" / "bootstrap"
        makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
        sources = {
            path.name: path.read_text(encoding="utf-8")
            for path in bootstrap_dir.iterdir()
            if path.is_file()
        }

        self.assertNotIn("FIRST_RUN", makefile)
        for name, source in sources.items():
            self.assertNotIn("FirstRun", source, name)
            self.assertNotIn("FIRST_RUN", source, name)
            self.assertNotIn("--first-run", source, name)

        arch_functions = sources["arch_functions"]
        ubuntu_functions = sources["ubuntu_functions"]
        self.assertIn("laptop-detect", arch_functions)
        self.assertIn("systemctl enable --now", arch_functions)
        self.assertIn('id -nG "$user"', ubuntu_functions)

    def test_every_bootstrap_entrypoint_parses_shared_arguments(self):
        bootstrap_dir = REPO_ROOT / ".local" / "scripts" / "bootstrap"
        for name in ("arch", "manjaro", "ubuntu", "ubuntu_windows", "mac", "work"):
            source = (bootstrap_dir / name).read_text(encoding="utf-8")
            self.assertIn('parse_bootstrap_args "$@"', source, name)

    def test_make_exposes_read_only_audit_target(self):
        makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("audit-installation:", makefile)
        self.assertIn("audit_installation.py", makefile)

    def test_make_exposes_one_ordered_workspace_target(self):
        makefile = (REPO_ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("workspace:", makefile)
        for old_target in (
            "sync-workspace:",
            "sync-workspace-dry-run:",
            "update-repos:",
            "audit-policies:",
        ):
            self.assertNotIn(old_target, makefile)

        bootstrap_workspace = makefile.split("\nbootstrap-workspace:", 1)[1].split("\n\n", 1)[0]
        workspace = makefile.split("\nworkspace:", 1)[1].split("\n\n", 1)[0]
        self.assertIn("sync.sh", bootstrap_workspace)
        self.assertIn("workspace: bootstrap-workspace", makefile)
        self.assertIn("build-repos.py", workspace)
        self.assertNotIn("audit-policies.py", workspace)

    def test_profiles_derive_packages_from_active_bootstrap_functions(self):
        audit = load_audit_module()

        ubuntu = audit.expected_packages(REPO_ROOT, "ubuntu")
        mac = audit.expected_packages(REPO_ROOT, "mac")
        work = audit.expected_packages(REPO_ROOT, "work")

        self.assertIn(audit.Package("apt", "age"), ubuntu)
        self.assertIn(audit.Package("apt", "smartmontools"), ubuntu)
        self.assertIn(audit.Package("apt", "stow"), ubuntu)
        self.assertIn(audit.Package("snap", "code"), ubuntu)
        self.assertIn(audit.Package("apt", "antigravity"), ubuntu)
        self.assertIn(audit.Package("snap", "obsidian"), ubuntu)
        self.assertNotIn(audit.Package("snap", "android-studio"), ubuntu)
        # The video editors: the official OpenShot snap (not the PPA or the archive build) and
        # Blender's classic snap on Ubuntu, the distro packages on Arch, casks on macOS.
        self.assertIn(audit.Package("snap", "openshot-qt"), ubuntu)
        self.assertIn(audit.Package("snap", "blender"), ubuntu)
        self.assertIn(audit.Package("brew-cask", "blender"), mac)
        self.assertIn(audit.Package("brew-cask", "openshot-video-editor"), mac)
        self.assertIn(audit.Package("brew-cask", "tor-browser"), mac)
        self.assertIn(audit.Package("brew-cask", "antigravity"), mac)
        self.assertIn(audit.Package("brew", "age"), mac)
        self.assertIn(audit.Package("brew", "opencode"), mac)
        self.assertIn(audit.Package("brew", "pi-coding-agent"), mac)
        self.assertIn(audit.Package("brew-cask", "copilot-cli"), mac)
        self.assertIn(audit.Package("brew", "aider"), mac)
        self.assertIn(audit.Package("brew", "sops"), mac)
        self.assertIn(audit.Package("brew", "stow"), mac)
        self.assertIn(audit.Package("brew", "google-chrome"), mac)
        self.assertIn(audit.Package("brew-cask", "obsidian"), mac)
        self.assertIn(audit.Package("apt", "age"), work)
        self.assertIn(audit.Package("apt", "docker-ce"), work)
        # The IDEs install from vendor apt repositories so the weekly upgrade updates them.
        for package in ("code", "cursor", "antigravity"):
            self.assertIn(audit.Package("apt", package), work)
        self.assertIn(audit.Package("apt", "cursor"), ubuntu)
        self.assertIn(audit.Package("snap", "openshot-qt"), work)
        self.assertIn(audit.Package("snap", "blender"), work)

    def test_blender_snap_is_classic_so_the_fix_command_says_so(self):
        audit = load_audit_module()

        for profile in ("ubuntu", "work"):
            declared = audit.expected_packages(REPO_ROOT, profile)
            blender = next(package for package in declared if package == audit.Package("snap", "blender"))
            openshot = next(package for package in declared if package == audit.Package("snap", "openshot-qt"))
            self.assertTrue(blender.classic, f"{profile}: Blender's official snap needs --classic")
            self.assertFalse(openshot.classic, f"{profile}: the OpenShot snap is strictly confined")

    def test_ubuntu_and_work_install_telegram_desktop_from_the_official_snap(self):
        audit = load_audit_module()
        base_functions = (REPO_ROOT / ".local/scripts/bootstrap/base_functions").read_text(encoding="utf-8")

        for profile, uninstaller in (
            ("ubuntu", "uninstall_ubuntu_functions"),
            ("work", "uninstall_work_functions"),
        ):
            declared = audit.expected_packages(REPO_ROOT, profile)
            telegram = next(
                (package for package in declared if package == audit.Package("snap", "telegram-desktop")),
                None,
            )
            self.assertIsNotNone(telegram, f"{profile}: the bootstrap must install the Telegram Desktop snap")
            self.assertFalse(telegram.classic, f"{profile}: Telegram's official snap is strictly confined")
            uninstall = (REPO_ROOT / ".local/scripts/bootstrap" / uninstaller).read_text(encoding="utf-8")
            self.assertTrue(
                "snap remove telegram-desktop" in uninstall
                or ("common_snaps_uninstall" in uninstall and "snap remove telegram-desktop" in base_functions),
                f"{profile}: the uninstaller must remove it",
            )

    def test_ubuntu_and_work_share_common_bootstrap_helpers(self):
        audit = load_audit_module()
        bootstrap_dir = REPO_ROOT / ".local" / "scripts" / "bootstrap"
        ubuntu = (bootstrap_dir / "ubuntu").read_text(encoding="utf-8")
        ubuntu_funcs = (bootstrap_dir / "ubuntu_functions").read_text(encoding="utf-8")
        ubuntu_wsl = (bootstrap_dir / "ubuntu_windows").read_text(encoding="utf-8")
        work = (bootstrap_dir / "work").read_text(encoding="utf-8")
        work_funcs = (bootstrap_dir / "work_functions").read_text(encoding="utf-8")
        uninstall_ubuntu = (bootstrap_dir / "uninstall_ubuntu").read_text(encoding="utf-8")
        uninstall_ubuntu_funcs = (bootstrap_dir / "uninstall_ubuntu_functions").read_text(encoding="utf-8")
        uninstall_work = (bootstrap_dir / "uninstall_work").read_text(encoding="utf-8")
        uninstall_work_funcs = (bootstrap_dir / "uninstall_work_functions").read_text(encoding="utf-8")
        arch_funcs = (bootstrap_dir / "arch_functions").read_text(encoding="utf-8")
        mac_funcs = (bootstrap_dir / "mac_functions").read_text(encoding="utf-8")

        for helper in (
            "ubuntu_prepare_environment",
            "ubuntu_apt_update_and_upgrade",
        ):
            self.assertIn(helper, ubuntu)
            self.assertIn(helper, work)
            self.assertIn(helper, ubuntu_wsl)
        for desktop_script in (ubuntu, work):
            self.assertIn("apply_high_dpi_if_requested", desktop_script)
            self.assertIn("ubuntu_gnome_desktop_install", desktop_script)
        self.assertIn("bootstrap_enable_logging ubuntu", ubuntu)
        self.assertIn("bootstrap_enable_logging ubuntu-windows", ubuntu_wsl)
        self.assertIn("bootstrap_enable_logging work", work)
        self.assertIn("configure_default_shell", ubuntu_funcs)
        self.assertIn("configure_default_shell", work)

        for shared_pkg_fn in audit.SHARED_PACKAGE_FUNCTIONS:
            self.assertIn(shared_pkg_fn, ubuntu + "\n" + ubuntu_funcs)
            self.assertIn(shared_pkg_fn, work + "\n" + work_funcs)

        for shared_uninstall_fn in (
            "ubuntu_cli_base_uninstall",
            "ubuntu_python_uninstall",
            "ubuntu_desktop_base_uninstall",
            "ubuntu_gnome_desktop_uninstall",
            "ide_apt_sources_uninstall",
            "chrome_uninstall",
            "common_snaps_uninstall",
            "common_ai_tools_uninstall",
        ):
            self.assertIn(shared_uninstall_fn, uninstall_ubuntu + "\n" + uninstall_ubuntu_funcs)
            self.assertIn(shared_uninstall_fn, uninstall_work + "\n" + uninstall_work_funcs)

        self.assertNotIn("neofetch", uninstall_work_funcs)
        self.assertNotIn("credential.helper", uninstall_work_funcs)
        self.assertNotIn("pip uninstall -y vim-vint", uninstall_work_funcs)
        for obsolete in ("albert_install", "i3_install", "optional", "anaconda", "touchpad_speed"):
            self.assertNotRegex(ubuntu_funcs, rf"(?m)^\s*{obsolete}\s*\(")
        self.assertIn("ollama_install", arch_funcs)
        self.assertIn("ollama_install", mac_funcs)

        ubuntu_pkgs = {pkg.name for pkg in audit.expected_packages(REPO_ROOT, "ubuntu")}
        work_pkgs = {pkg.name for pkg in audit.expected_packages(REPO_ROOT, "work")}
        wsl_pkgs = {pkg.name for pkg in audit.expected_packages(REPO_ROOT, "ubuntu-windows")}
        for common_cli in ("jq", "tmux", "tree", "vim-gtk3", "ripgrep", "fd-find", "fastfetch", "pipx"):
            self.assertIn(common_cli, ubuntu_pkgs)
            self.assertIn(common_cli, work_pkgs)
        for desktop_only in ("thunderbird", "bleachbit", "cursor", "antigravity", "blender", "openshot-qt"):
            self.assertNotIn(desktop_only, wsl_pkgs)

    def test_davinci_resolve_prerequisites_follow_the_profiles_that_call_the_step(self):
        audit = load_audit_module()
        prerequisites = ("unzip", "libfuse2t64", "libapr1t64", "libaprutil1t64", "libglu1-mesa")

        for profile in ("ubuntu", "work"):
            declared = audit.bootstrap_installed_packages(REPO_ROOT, profile)
            for name in prerequisites:
                self.assertIn(audit.Package("apt", name), declared, f"{profile} must declare {name} for DaVinci Resolve")
        # WSL has no desktop to run a video editor on, and Arch, Manjaro, and macOS do not call the step.
        for profile in ("ubuntu-windows", "arch", "manjaro", "mac"):
            declared = audit.bootstrap_installed_packages(REPO_ROOT, profile)
            for name in prerequisites:
                self.assertNotIn(audit.Package("apt", name), declared, f"{profile} must not declare {name}")

    def test_ubuntu_based_profiles_install_verified_sops_binary(self):
        base_functions = (
            REPO_ROOT / ".local" / "scripts" / "bootstrap" / "base_functions"
        ).read_text(encoding="utf-8")

        self.assertIn("sops_install()", base_functions)
        self.assertIn("sops-v${version}.checksums.txt", base_functions)
        self.assertIn("sha256sum -c", base_functions)
        for bootstrap_name in ("ubuntu", "ubuntu_windows", "work"):
            bootstrap = (
                REPO_ROOT / ".local" / "scripts" / "bootstrap" / bootstrap_name
            ).read_text(encoding="utf-8")
            self.assertRegex(bootstrap, r"(?m)^\s*sops_install$")
            if bootstrap_name != "work":
                self.assertNotRegex(bootstrap, r"(?m)^brew_install$")

    def test_arch_and_manjaro_profiles_remain_distinct(self):
        audit = load_audit_module()

        arch = audit.expected_packages(REPO_ROOT, "arch")
        manjaro = audit.expected_packages(REPO_ROOT, "manjaro")

        self.assertIn(audit.Package("pacman", "age"), arch)
        self.assertIn(audit.Package("pacman", "opencode"), arch)
        self.assertIn(audit.Package("pacman", "sops"), arch)
        self.assertIn(audit.Package("pacman", "blender"), arch)
        self.assertIn(audit.Package("pacman", "openshot"), arch)
        self.assertIn(audit.Package("pacman", "blender"), manjaro)
        self.assertIn(audit.Package("pacman", "openshot"), manjaro)
        self.assertIn(audit.Package("pacman", "stow"), arch)
        self.assertIn(audit.Package("yay", "warp-terminal-bin"), arch)
        self.assertIn(audit.Package("yay", "pi-coding-agent-bin"), arch)
        self.assertIn(audit.Package("yay", "github-copilot-cli"), arch)
        self.assertIn(audit.Package("yay", "aider-chat"), arch)
        self.assertNotIn(audit.Package("pacman", "opencode"), manjaro)
        self.assertNotIn(audit.Package("yay", "pi-coding-agent-bin"), manjaro)
        self.assertNotIn(audit.Package("yay", "github-copilot-cli"), manjaro)
        self.assertNotIn(audit.Package("yay", "aider-chat"), manjaro)
        self.assertNotIn(audit.Package("snap", "whatsie"), arch)
        self.assertIn(audit.Package("snap", "whatsie"), manjaro)

    def test_automation_contract_matches_installer_assets(self):
        audit = load_audit_module()

        self.assertEqual(
            audit.LINUX_USER_TIMERS,
            (
                "cuberhaus-workspace-pull.timer",
                "cuberhaus-desktop-shortcut-cleanup.timer",
            ),
        )
        self.assertEqual(audit.MACOS_AGENTS, ("com.cuberhaus.workspace-pull",))

    def run_automation_audit(self, audit, profile, succeeds):
        """Run the automation audit with every systemctl or launchctl query answered by succeeds."""
        reporter = audit.Reporter()
        output = io.StringIO()
        with (
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/tool"),
            mock.patch.object(audit, "command_succeeds", side_effect=succeeds),
            contextlib.redirect_stdout(output),
        ):
            audit.audit_automations(profile, reporter)
        return reporter, output.getvalue()

    def test_automation_audit_flags_a_package_upgrade_job_left_by_an_older_install(self):
        audit = load_audit_module()

        def only_current_timers(command):
            return command[-1] in audit.LINUX_USER_TIMERS

        reporter, output = self.run_automation_audit(audit, "ubuntu", only_current_timers)
        self.assertEqual(reporter.issues, 0, output)
        self.assertIn("All expected systemd timers are enabled and active.", output)

        for timer in audit.RETIRED_LINUX_TIMERS:
            with self.subTest(timer):
                reporter, output = self.run_automation_audit(
                    audit, "ubuntu", lambda command, timer=timer: only_current_timers(command) or command[-1] == timer
                )
                self.assertEqual(reporter.issues, 1, output)
                self.assertIn(f"[DRIFT] {timer} still upgrades packages weekly", output)
                self.assertIn("make install-automations", output)

        with tempfile.TemporaryDirectory() as home:
            agents = pathlib.Path(home) / "Library" / "LaunchAgents"
            agents.mkdir(parents=True)
            for label in audit.MACOS_AGENTS:
                (agents / f"{label}.plist").touch()
            with mock.patch.object(audit.pathlib.Path, "home", return_value=pathlib.Path(home)):
                reporter, output = self.run_automation_audit(audit, "mac", lambda command: True)
                self.assertEqual(reporter.issues, 0, output)
                (agents / f"{audit.RETIRED_MACOS_AGENT}.plist").touch()
                reporter, output = self.run_automation_audit(audit, "mac", lambda command: True)
            self.assertEqual(reporter.issues, 1, output)
            self.assertIn(f"[DRIFT] {audit.RETIRED_MACOS_AGENT} still upgrades packages weekly", output)

    def test_every_audited_timer_ships_with_a_service_that_shows_notifications(self):
        audit = load_audit_module()
        units = REPO_ROOT / ".config" / "systemd" / "user"

        for timer in audit.LINUX_USER_TIMERS:
            with self.subTest(timer):
                timer_text = (units / timer).read_text(encoding="utf-8")
                service = timer.removesuffix(".timer") + ".service"
                self.assertIn(f"Unit={service}", timer_text)
                service_text = (units / service).read_text(encoding="utf-8")
                exec_lines = [line for line in service_text.splitlines() if line.startswith("ExecStart=")]
                self.assertEqual(len(exec_lines), 1)
                self.assertTrue(exec_lines[0].endswith(" --notify"), exec_lines[0])

    def test_apt_policy_parser_reads_versions_and_repository_presence(self):
        audit = load_audit_module()
        from_repository = """\
cursor:
  Installed: 3.19.19-1788887598
  Candidate: 3.19.19-1788887598
  Version table:
 *** 3.19.19-1788887598 500
        500 https://downloads.cursor.com/aptrepo stable/main amd64 Packages
        100 /var/lib/dpkg/status
"""
        upgradable = """\
cursor:
  Installed: 3.19.19-1788887598
  Candidate: 3.22.12-1790000000
  Version table:
     3.22.12-1790000000 500
        500 https://downloads.cursor.com/aptrepo stable/main amd64 Packages
 *** 3.19.19-1788887598 100
        100 /var/lib/dpkg/status
"""
        # What apt prints once a release upgrade has disabled the vendor source.
        orphaned = """\
antigravity:
  Installed: 1.23.2-1776332190
  Candidate: 1.23.2-1776332190
  Version table:
 *** 1.23.2-1776332190 100
        100 /var/lib/dpkg/status
"""

        self.assertEqual(
            audit.parse_apt_policy(from_repository),
            ("3.19.19-1788887598", "3.19.19-1788887598", True),
        )
        self.assertEqual(
            audit.parse_apt_policy(upgradable),
            ("3.19.19-1788887598", "3.22.12-1790000000", True),
        )
        self.assertEqual(
            audit.parse_apt_policy(orphaned),
            ("1.23.2-1776332190", "1.23.2-1776332190", False),
        )
        self.assertEqual(audit.parse_apt_policy(""), ("(none)", "(none)", False))

    def run_ide_update_channel_audit(self, audit, installed, policies):
        """Run the IDE update-channel audit against fake dpkg and apt state."""

        def fake_run(command, cwd=None):
            return subprocess.CompletedProcess(command, 0, stdout=policies[command[-1]], stderr="")

        reporter = audit.Reporter()
        output = io.StringIO()
        with (
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/tool"),
            mock.patch.object(audit, "installed_package_names", return_value=installed),
            mock.patch.object(audit, "run", side_effect=fake_run),
            contextlib.redirect_stdout(output),
        ):
            audit.audit_ide_update_channels(reporter)
        return reporter, output.getvalue()

    def test_ide_update_channel_audit_reports_each_state(self):
        audit = load_audit_module()
        policies = {
            "code": "code:\n  Installed: 1.140.0-1\n  Candidate: 1.140.0-1\n  Version table:\n"
            " *** 1.140.0-1 500\n        500 https://packages.microsoft.com/repos/code stable/main amd64 Packages\n",
            "cursor": "cursor:\n  Installed: 3.19.19-1\n  Candidate: 3.22.12-1\n  Version table:\n"
            "     3.22.12-1 500\n        500 https://downloads.cursor.com/aptrepo stable/main amd64 Packages\n"
            " *** 3.19.19-1 100\n        100 /var/lib/dpkg/status\n",
            "antigravity": "antigravity:\n  Installed: 1.23.2-1\n  Candidate: 1.23.2-1\n  Version table:\n"
            " *** 1.23.2-1 100\n        100 /var/lib/dpkg/status\n",
        }

        reporter, output = self.run_ide_update_channel_audit(
            audit, {"code", "cursor", "antigravity", "unrelated"}, policies
        )

        self.assertIn("IDE update channels", output)
        self.assertIn("[OK] code 1.140.0-1 is the newest version its apt source offers.", output)
        self.assertIn("[WARN] cursor 3.19.19-1 can be upgraded to 3.22.12-1.", output)
        self.assertIn("[DRIFT] antigravity 1.23.2-1 has no enabled apt source, so it never updates.", output)
        self.assertIn("Fix: make repair REPAIR=ide-repos", output)
        # The warning names one package, so the command upgrades that package, not the whole system.
        self.assertIn("Fix: sudo apt-get update && sudo apt-get install --only-upgrade cursor\n", output)
        self.assertNotIn("full-upgrade", output)
        self.assertEqual((reporter.issues, reporter.warnings), (1, 1))

    def test_ide_update_channel_audit_only_covers_installed_ide_packages(self):
        audit = load_audit_module()

        # No IDE .deb installed: stay silent instead of printing an empty section.
        reporter, output = self.run_ide_update_channel_audit(audit, {"bash", "coreutils"}, {})
        self.assertEqual(output, "")
        self.assertEqual((reporter.issues, reporter.warnings), (0, 0))

        # Only the installed one is inspected, so a missing policy entry would raise KeyError.
        policies = {
            "code": "code:\n  Installed: 1.140.0-1\n  Candidate: 1.140.0-1\n  Version table:\n"
            " *** 1.140.0-1 500\n        500 https://packages.microsoft.com/repos/code stable/main amd64 Packages\n"
        }
        reporter, output = self.run_ide_update_channel_audit(audit, {"code"}, policies)
        self.assertIn("[OK] code", output)
        self.assertNotIn("cursor", output)

        # Machines without dpkg or apt (Arch, macOS) skip the section silently.
        quiet = io.StringIO()
        reporter = audit.Reporter()
        with (
            mock.patch.object(audit.shutil, "which", return_value=None),
            contextlib.redirect_stdout(quiet),
        ):
            audit.audit_ide_update_channels(reporter)
        self.assertEqual(quiet.getvalue(), "")
        self.assertEqual((reporter.issues, reporter.warnings), (0, 0))

    def test_main_audits_ide_update_channels_after_package_declarations(self):
        source = AUDIT_PATH.read_text(encoding="utf-8")

        self.assertRegex(
            source,
            r"audit_packages\(packages, reporter, profile\)\n\s+audit_ide_update_channels\(reporter\)",
        )

    def test_cursor_installed_outside_apt_mirrors_the_bootstrap_check(self):
        audit = load_audit_module()
        bootstrap = (REPO_ROOT / ".local" / "scripts" / "bootstrap" / "base_functions").read_text(encoding="utf-8")

        # The audit and cursor_is_installed must agree on what a complete AppImage is.
        self.assertIn(f"-ge {audit.MIN_APPIMAGE_BYTES}", bootstrap)

        with tempfile.TemporaryDirectory() as home:
            app_image = pathlib.Path(home) / "Applications" / "cursor.AppImage"
            with (
                mock.patch.object(pathlib.Path, "home", return_value=pathlib.Path(home)),
                mock.patch.object(audit.shutil, "which", return_value=None),
            ):
                self.assertFalse(audit.cursor_installed_outside_apt(), "nothing installed")

                app_image.parent.mkdir()
                app_image.write_bytes(b"interrupted download")
                self.assertFalse(audit.cursor_installed_outside_apt(), "a truncated AppImage must not count")

                app_image.write_bytes(bytes(audit.MIN_APPIMAGE_BYTES))
                self.assertTrue(audit.cursor_installed_outside_apt(), "a complete AppImage counts")

                app_image.unlink()
                with mock.patch.object(audit.shutil, "which", return_value="/usr/bin/cursor"):
                    self.assertTrue(audit.cursor_installed_outside_apt(), "a cursor command counts")

    def audit_declared_packages(self, audit, declared, installed, manager="apt", candidates=None, profile=None):
        """Run the package-declaration audit against a fake set of installed names.

        `declared` holds names, or Package objects when a test needs the snap flag.
        `candidates` fakes the apt names an enabled source offers; None means apt-cache cannot tell.
        """
        reporter = audit.Reporter()
        output = io.StringIO()
        packages = {item if isinstance(item, audit.Package) else audit.Package(manager, item) for item in declared}
        with (
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/tool"),
            mock.patch.object(audit, "installed_package_names", return_value=installed),
            mock.patch.object(audit, "apt_names_with_candidate", return_value=candidates),
            contextlib.redirect_stdout(output),
        ):
            audit.audit_packages(packages, reporter, profile)
        return reporter, output.getvalue()

    def test_missing_package_names_are_red_and_the_rest_of_the_line_is_not(self):
        audit = load_audit_module()
        red, cyan, reset = "\033[31m", "\033[36m", "\033[0m"

        with mock.patch.object(audit, "color_enabled", return_value=True):
            _, output = self.audit_declared_packages(audit, ["tree", "fd", "jq"], {"jq"})

        self.assertIn(f"[MISSING] 2 expected apt package(s): {red}fd{reset}, {red}tree{reset}\n", output)
        # The command under it stays the command colour: a package name is never mistaken for one.
        self.assertIn(f"Fix: {cyan}sudo apt-get install -y fd tree{reset}\n", output)

    def test_missing_package_names_are_plain_text_when_color_is_off(self):
        audit = load_audit_module()

        with mock.patch.object(audit, "color_enabled", return_value=False):
            _, output = self.audit_declared_packages(audit, ["tree", "fd"], set())

        self.assertNotIn("\033", output)
        self.assertIn("[MISSING] 2 expected apt package(s): fd, tree\n", output)

    def test_alternative_install_satisfies_a_declared_package(self):
        audit = load_audit_module()
        cursor = audit.Package("apt", "cursor")

        with mock.patch.dict(audit.ALTERNATIVE_INSTALLS, {cursor: lambda: True}):
            reporter, output = self.audit_declared_packages(audit, ["cursor"], set())
        self.assertEqual(reporter.issues, 0)
        self.assertIn("[OK] All 1 expected apt package(s) are installed.", output)

        with mock.patch.dict(audit.ALTERNATIVE_INSTALLS, {cursor: lambda: False}):
            reporter, output = self.audit_declared_packages(audit, ["cursor"], set())
        self.assertEqual(reporter.issues, 1)
        self.assertIn("[MISSING] 1 expected apt package(s): cursor", output)

    def test_t64_renamed_library_satisfies_its_old_apt_name(self):
        audit = load_audit_module()

        # Ubuntu 24.04+ ships libfuse2 as libfuse2t64, which still provides the old name.
        reporter, _ = self.audit_declared_packages(audit, ["libfuse2"], {"libfuse2t64"})
        self.assertEqual(reporter.issues, 0)

        # Only the exact rename counts, and only for apt.
        reporter, output = self.audit_declared_packages(audit, ["libfuse2"], {"libfuse2x", "libfuse2-dev"})
        self.assertEqual(reporter.issues, 1)
        self.assertIn("libfuse2", output)
        reporter, _ = self.audit_declared_packages(audit, ["libfuse2"], {"libfuse2t64"}, manager="pacman")
        self.assertEqual(reporter.issues, 1)

    def capture_audit(self, audit, call):
        """Run an audit function against a fresh Reporter and return it with everything it printed."""
        reporter = audit.Reporter()
        output = io.StringIO()
        with contextlib.redirect_stdout(output):
            call(reporter)
        return reporter, output.getvalue()

    def test_reporter_aligns_extra_fix_lines_under_the_first(self):
        audit = load_audit_module()

        _, output = self.capture_audit(
            audit,
            lambda reporter: (
                reporter.result("MISSING", "two things", ["first command", "", "# a note"]),
                reporter.result("OK", "nothing to fix"),
            ),
        )

        self.assertEqual(
            output,
            "  [MISSING] two things\n         Fix: first command\n              # a note\n  [OK] nothing to fix\n",
        )

    def test_no_finding_points_at_the_bootstrap_without_naming_it(self):
        source = AUDIT_PATH.read_text(encoding="utf-8")

        # A fix is a command the user can run, never "run the bootstrap" with no target.
        self.assertNotIn("Run the matching bootstrap target", source)

    def test_snap_declarations_keep_the_classic_flag_without_changing_identity(self):
        audit = load_audit_module()
        body = (
            "    snap list code &>/dev/null || sudo snap install code --classic\n"
            "    snap list obsidian &>/dev/null || sudo snap install obsidian\n"
        )

        packages = {package.name: package for package in audit.packages_in_function(body)}

        self.assertTrue(packages["code"].classic)
        self.assertFalse(packages["obsidian"].classic)
        # The flag is how it installs, not what it is: it must not split or reorder packages.
        self.assertEqual(audit.Package("snap", "code", True), audit.Package("snap", "code"))
        self.assertEqual(len({audit.Package("snap", "code", True), audit.Package("snap", "code")}), 1)
        self.assertEqual(sorted(packages.values()), [audit.Package("snap", "code"), audit.Package("snap", "obsidian")])

    def test_missing_packages_print_the_install_command_of_their_manager(self):
        audit = load_audit_module()
        commands = {
            "apt": "sudo apt-get install -y fd tree",
            "pacman": "sudo pacman -S --needed fd tree",
            "yay": "yay -S --needed fd tree",
            "brew": "brew install fd tree",
            "brew-cask": "brew install --cask fd tree",
        }

        for manager, command in commands.items():
            with self.subTest(manager=manager):
                reporter, output = self.audit_declared_packages(audit, ["tree", "fd"], set(), manager=manager)
                self.assertIn(f"[MISSING] 2 expected {manager} package(s): fd, tree\n         Fix: {command}\n", output)
                self.assertEqual(reporter.issues, 1)

    def test_missing_snaps_print_one_command_each_and_classic_only_when_declared(self):
        audit = load_audit_module()

        reporter, output = self.audit_declared_packages(
            audit, [audit.Package("snap", "code", True), audit.Package("snap", "obsidian")], set()
        )

        self.assertIn("Fix: sudo snap install code --classic\n", output)
        self.assertIn("\n" + " " * 14 + "sudo snap install obsidian\n", output)
        self.assertNotIn("obsidian --classic", output)
        self.assertEqual(reporter.issues, 1)

    def test_apt_names_without_a_candidate_get_the_update_command_and_a_note(self):
        audit = load_audit_module()

        reporter, output = self.audit_declared_packages(audit, ["tree", "neofetch"], set(), candidates={"tree"})

        self.assertIn("Fix: sudo apt-get install -y tree\n", output)
        self.assertIn("sudo apt-get update && sudo apt-get install -y neofetch\n", output)
        self.assertIn("# neofetch: apt shows no install candidate.", output)
        self.assertIn("(try: apt-cache search neofetch)", output)
        # One unknown name makes apt-get refuse the whole line, so it never shares a command.
        self.assertNotIn("neofetch tree", output)
        self.assertNotIn("tree neofetch", output)
        self.assertEqual(reporter.issues, 1)

    def test_apt_cache_that_cannot_tell_still_prints_the_plain_install_command(self):
        audit = load_audit_module()

        _, output = self.audit_declared_packages(audit, ["neofetch"], set(), candidates=None)

        self.assertIn("Fix: sudo apt-get install -y neofetch\n", output)
        self.assertNotIn("apt-get update", output)

    def test_t64_rename_counts_as_an_install_candidate(self):
        audit = load_audit_module()

        # libfuse2 exists only because libfuse2t64 provides it, and apt-get installs it by that name.
        _, output = self.audit_declared_packages(audit, ["libfuse2"], set(), candidates={"libfuse2t64"})

        self.assertIn("Fix: sudo apt-get install -y libfuse2\n", output)
        self.assertNotIn("apt-get update", output)

    def test_ide_package_without_its_vendor_source_points_at_the_profile_bootstrap(self):
        audit = load_audit_module()

        _, output = self.audit_declared_packages(audit, ["code", "tree"], set(), candidates={"tree"}, profile="work")

        self.assertIn("Fix: sudo apt-get install -y tree\n", output)
        self.assertIn("make bootstrap-work\n", output)
        self.assertIn("# code: no enabled apt source offers it yet;", output)
        self.assertNotIn("install -y code", output)

    def test_an_unavailable_package_tool_names_the_profile_bootstrap(self):
        audit = load_audit_module()
        reporter = audit.Reporter()
        output = io.StringIO()

        with mock.patch.object(audit.shutil, "which", return_value=None), contextlib.redirect_stdout(output):
            audit.audit_packages({audit.Package("apt", "tree")}, reporter, "ubuntu")

        self.assertIn("dpkg-query is unavailable; 1 apt package(s) cannot be verified.\n         Fix: make bootstrap-ubuntu\n", output.getvalue())

    def test_apt_candidate_lookup_makes_one_policy_call_and_reads_each_block(self):
        audit = load_audit_module()
        policy = (
            "tree:\n  Installed: (none)\n  Candidate: 2.2.1-1\n  Version table:\n"
            "     2.2.1-1 500\n        500 http://archive.ubuntu.com/ubuntu resolute/universe amd64 Packages\n"
            "libfuse2t64:\n  Installed: (none)\n  Candidate: 2.9.9-9\n  Version table:\n"
            "     2.9.9-9 500\n        500 http://archive.ubuntu.com/ubuntu resolute/main amd64 Packages\n"
            "ghost:\n  Installed: (none)\n  Candidate: (none)\n  Version table:\n"
        )
        calls = []

        def fake_run(command, cwd=None):
            calls.append(command)
            return subprocess.CompletedProcess(command, 0, stdout=policy, stderr="")

        with (
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/apt-cache"),
            mock.patch.object(audit, "run", side_effect=fake_run),
        ):
            offered = audit.apt_names_with_candidate(["tree", "libfuse2", "ghost", "neofetch"])

        self.assertEqual(offered, {"tree", "libfuse2t64"})
        self.assertEqual(len(calls), 1)
        self.assertEqual(calls[0][:4], ["env", "LC_ALL=C", "apt-cache", "policy"])
        self.assertEqual(
            set(calls[0][4:]),
            {"tree", "treet64", "libfuse2", "libfuse2t64", "ghost", "ghostt64", "neofetch", "neofetcht64"},
        )

    def test_apt_candidate_lookup_gives_no_answer_when_apt_cache_cannot_run(self):
        audit = load_audit_module()

        with mock.patch.object(audit.shutil, "which", return_value=None):
            self.assertIsNone(audit.apt_names_with_candidate(["tree"]))
        self.assertIsNone(audit.apt_names_with_candidate([]))
        failed = subprocess.CompletedProcess([], 100, stdout="E: broken", stderr="")
        with (
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/apt-cache"),
            mock.patch.object(audit, "run", return_value=failed),
        ):
            self.assertIsNone(audit.apt_names_with_candidate(["tree"]))

    def test_missing_stow_names_the_install_command_for_the_profile(self):
        audit = load_audit_module()
        commands = {
            "work": "sudo apt-get install -y stow",
            "ubuntu-windows": "sudo apt-get install -y stow",
            "manjaro": "sudo pacman -S --needed stow",
            "mac": "brew install stow",
            None: "make bootstrap-<profile>",
        }

        for profile, command in commands.items():
            with self.subTest(profile=profile), mock.patch.object(audit.shutil, "which", return_value=None):
                reporter, output = self.capture_audit(
                    audit, lambda reporter: audit.audit_stow(REPO_ROOT, reporter, profile)
                )
                self.assertIn(f"[MISSING] GNU Stow is not installed.\n         Fix: {command}\n", output)
                self.assertEqual(reporter.issues, 1)

    def test_color_is_only_for_a_terminal_and_never_with_no_color_or_a_dumb_terminal(self):
        audit = load_audit_module()
        terminal = mock.Mock()
        terminal.isatty.return_value = True
        cases = (
            ({"TERM": "xterm-256color"}, True),
            ({"TERM": "xterm-256color", "NO_COLOR": "1"}, False),
            ({"TERM": "dumb"}, False),
            # An empty NO_COLOR counts as unset (no-color.org).
            ({"TERM": "xterm-256color", "NO_COLOR": ""}, True),
        )

        for environment, expected in cases:
            with (
                self.subTest(environment=environment),
                mock.patch.object(audit.sys, "stdout", terminal),
                mock.patch.dict(audit.os.environ, environment, clear=True),
            ):
                self.assertIs(audit.color_enabled(), expected)
        # Captured by a test, piped, or redirected to a file: plain text whatever the environment says.
        with (
            mock.patch.object(audit.sys, "stdout", io.StringIO()),
            mock.patch.dict(audit.os.environ, {"TERM": "xterm-256color"}, clear=True),
        ):
            self.assertIs(audit.color_enabled(), False)

    def test_fix_lines_color_the_command_and_gray_the_note_but_leave_prose_alone(self):
        audit = load_audit_module()
        cyan, gray, reset = "\033[36m", "\033[90m", "\033[0m"

        with mock.patch.object(audit, "color_enabled", return_value=True):
            _, output = self.capture_audit(
                audit,
                lambda reporter: (
                    reporter.result("DRIFT", "stale", ["make dry-run", "make restow", "# the first only previews"]),
                    reporter.result("DRIFT", "PATH", audit.Prose("Start a new login shell")),
                ),
            )

        self.assertEqual(
            output,
            "  [DRIFT] stale\n"
            f"         Fix: {cyan}make dry-run{reset}\n"
            f"              {cyan}make restow{reset}\n"
            f"              {gray}# the first only previews{reset}\n"
            "  [DRIFT] PATH\n"
            "         Fix: Start a new login shell\n",
        )

    def test_fix_lines_are_plain_text_when_color_is_off(self):
        audit = load_audit_module()

        with mock.patch.object(audit, "color_enabled", return_value=False):
            _, output = self.capture_audit(
                audit, lambda reporter: reporter.result("DRIFT", "stale", ["make restow", "# a note"])
            )

        self.assertNotIn("\033", output)
        self.assertEqual(output, "  [DRIFT] stale\n         Fix: make restow\n              # a note\n")

    def test_the_prose_fixes_are_marked_so_they_are_not_colored_as_commands(self):
        audit = load_audit_module()
        printed = []
        reporter = audit.Reporter()
        with (
            mock.patch.object(reporter, "result", side_effect=lambda status, message, remedy="": printed.append(remedy)),
            mock.patch.dict(audit.os.environ, {"EDITOR": "mycustomeditor", "VISUAL": "vim", "PATH": "/usr/bin"}, clear=True),
            mock.patch.object(audit.shutil, "which", side_effect=lambda name: "/usr/bin/vim" if name == "vim" else None),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            audit.audit_environment(REPO_ROOT, reporter, "work")

        prose = [remedy for remedy in printed if remedy and not isinstance(remedy, list)]
        self.assertTrue(prose)
        for remedy in prose:
            if "install mycustomeditor" in remedy or "Start a new login shell" in remedy:
                self.assertIsInstance(remedy, audit.Prose, remedy)

    def test_stow_drift_fix_is_two_pasteable_commands_then_a_note(self):
        audit = load_audit_module()
        pending = "LINK: .pytest_cache => cuberhaus/dotfiles/.pytest_cache\nWARNING! stowing dotfiles would cause conflicts:\n"
        stow = subprocess.CompletedProcess(["stow"], 1, stdout=pending, stderr="")

        with (
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/stow"),
            mock.patch.object(audit, "run", return_value=stow),
            mock.patch.object(audit, "output_width", return_value=80),
        ):
            reporter, output = self.capture_audit(audit, lambda reporter: audit.audit_stow(REPO_ROOT, reporter, "work"))

        self.assertIn(
            "  [DRIFT] Stow reports 2 pending action/conflict line(s).\n"
            "         Fix: make dry-run\n"
            "              make restow\n"
            "              # dry-run only previews. restow first moves each conflicting file\n"
            "              # to ~/.dotfiles-backup/<timestamp>/, then relinks; restart open\n"
            "              # shells afterward.\n",
            output,
        )
        self.assertEqual(reporter.issues, 1)

    def test_missing_editor_and_font_name_the_install_command_for_the_profile(self):
        audit = load_audit_module()
        commands = {
            "ubuntu": ("sudo apt-get install -y vim", "sudo apt-get install -y fonts-powerline"),
            "mac": ("brew install neovim", "brew install --cask font-meslo-lg-nerd-font"),
            "arch": ("sudo pacman -S --needed vim", "make bootstrap-arch"),
        }

        for profile, (editor, font) in commands.items():
            with (
                self.subTest(profile=profile),
                mock.patch.object(audit.shutil, "which", return_value=None),
                mock.patch.object(audit, "font_families", return_value="DejaVu Sans"),
            ):
                reporter, output = self.capture_audit(
                    audit, lambda reporter: audit.audit_editors_and_fonts(profile, reporter)
                )
                self.assertIn(f"Fix: {editor}\n", output)
                self.assertIn(f"Fix: {font}\n", output)
                self.assertEqual(reporter.issues, 2)

    def test_unavailable_editor_variables_name_a_fix(self):
        audit = load_audit_module()
        environment = {"EDITOR": "vim", "VISUAL": "mycustomeditor --wait", "DOTFILES": str(REPO_ROOT)}

        with (
            mock.patch.dict("os.environ", environment),
            mock.patch.object(audit.shutil, "which", return_value=None),
        ):
            _, output = self.capture_audit(audit, lambda reporter: audit.audit_environment(REPO_ROOT, reporter, "work"))

        self.assertIn("EDITOR points to unavailable command: vim\n         Fix: sudo apt-get install -y vim\n", output)
        self.assertIn(
            "VISUAL points to unavailable command: mycustomeditor --wait\n"
            "         Fix: install mycustomeditor, or point VISUAL at an installed editor in ~/.zshenv\n",
            output,
        )

    def run_git_credential_helper_audit(self, audit, stdout, returncode=0):
        """Run the credential-helper audit against a fake `git config --get-regexp` answer."""
        commands = []

        def fake_run(command, cwd=None):
            commands.append(command)
            return subprocess.CompletedProcess(command, returncode, stdout=stdout, stderr="")

        reporter = audit.Reporter()
        output = io.StringIO()
        with mock.patch.object(audit, "run", side_effect=fake_run), contextlib.redirect_stdout(output):
            audit.audit_git_credential_helpers(reporter)
        return reporter, output.getvalue(), commands

    def test_git_audit_flags_every_helper_that_saves_passwords_in_plain_text(self):
        audit = load_audit_module()

        for helper in (
            "store",
            "store --file=/tmp/credentials",
            "store --file /tmp/credentials",
            "!git credential-store",
            "!/usr/lib/git-core/git-credential-store --file x",
            "/usr/lib/git-core/git-credential-store",
        ):
            with self.subTest(helper=helper):
                reporter, output, commands = self.run_git_credential_helper_audit(
                    audit, f"credential.helper {helper}\n"
                )
                self.assertEqual((reporter.issues, reporter.warnings), (1, 0))
                self.assertIn(f"[DRIFT] git credential.helper is {helper!r}", output)
                self.assertIn("saves passwords in plain text", output)
                self.assertIn("Fix: git config --global credential.helper 'cache --timeout=28800'", output)
                # Global scope only, and every credential.*.helper key, not just the generic one.
                self.assertEqual(commands[0][:4], ["git", "config", "--global", "--get-regexp"])

    def test_git_audit_flags_a_host_specific_helper_that_saves_passwords(self):
        audit = load_audit_module()

        reporter, output, _ = self.run_git_credential_helper_audit(
            audit,
            "credential.helper cache --timeout=28800\ncredential.https://gitlab.com.helper store\n",
        )

        self.assertEqual(reporter.issues, 1)
        self.assertIn("[DRIFT] git credential.https://gitlab.com.helper is 'store'", output)
        self.assertIn(
            "Fix: git config --global credential.https://gitlab.com.helper 'cache --timeout=28800'",
            output,
        )

    def test_git_audit_accepts_helpers_that_do_not_save_passwords_in_plain_text(self):
        audit = load_audit_module()
        gh = (
            "credential.https://github.com.helper \n"
            "credential.https://github.com.helper !/usr/bin/gh auth git-credential\n"
        )

        for config in (
            "credential.helper cache --timeout=28800\n",
            "credential.helper cache\n",
            "credential.helper libsecret\n",
            "credential.helper osxkeychain\n",
            "credential.helper manager\n",
            # git credential-store-more is another helper, not the plain-text one.
            "credential.helper store-more\n",
            # The gh helper for one host, after the empty value that resets the list.
            "credential.helper cache --timeout=28800\n" + gh,
        ):
            with self.subTest(config=config):
                reporter, output, _ = self.run_git_credential_helper_audit(audit, config)
                self.assertEqual((reporter.issues, reporter.warnings), (0, 0))
                self.assertIn("[OK] git credential helpers do not save passwords in plain text.", output)

    def test_git_audit_treats_no_helper_as_fine_and_an_unreadable_config_as_unknown(self):
        audit = load_audit_module()

        # No helper at all: git asks every time and saves nothing.
        reporter, output, _ = self.run_git_credential_helper_audit(audit, "", returncode=1)
        self.assertEqual((reporter.issues, reporter.warnings), (0, 0))
        self.assertIn("[OK] git has no global credential helper", output)

        # Only the empty value that resets the list is still no helper.
        reporter, output, _ = self.run_git_credential_helper_audit(
            audit, "credential.https://github.com.helper \n"
        )
        self.assertEqual((reporter.issues, reporter.warnings), (0, 0))
        self.assertIn("[OK] git has no global credential helper", output)

        # A config git cannot read says nothing about its helpers: never report that as fine.
        reporter, output, _ = self.run_git_credential_helper_audit(
            audit, "fatal: bad config line 1 in file /home/user/.gitconfig\n", returncode=128
        )
        self.assertEqual((reporter.issues, reporter.warnings), (0, 1))
        self.assertIn("[WARN] The global git config could not be read", output)
        self.assertNotIn("[OK]", output)

    def test_git_configuration_audit_includes_the_credential_helpers(self):
        audit = load_audit_module()

        def fake_run(command, cwd=None):
            if "--get-regexp" in command:
                return subprocess.CompletedProcess(command, 0, stdout="credential.helper store\n", stderr="")
            values = {"user.name": "cuberhaus", "user.email": "polcg10@gmail.com"}
            return subprocess.CompletedProcess(command, 0, stdout=values[command[-1]] + "\n", stderr="")

        reporter = audit.Reporter()
        output = io.StringIO()
        with mock.patch.object(audit, "run", side_effect=fake_run), contextlib.redirect_stdout(output):
            audit.audit_git_configuration(reporter)

        self.assertIn("[OK] git user.name is cuberhaus.", output.getvalue())
        self.assertIn("[DRIFT] git credential.helper is 'store'", output.getvalue())
        self.assertEqual(reporter.issues, 1)

    def test_secure_credential_helper_is_the_same_everywhere(self):
        audit = load_audit_module()
        bootstrap = (REPO_ROOT / ".local" / "scripts" / "bootstrap" / "base_functions").read_text(
            encoding="utf-8"
        )
        mini = (REPO_ROOT / ".local" / "Mini" / ".gitconfig").read_text(encoding="utf-8")
        source = AUDIT_PATH.read_text(encoding="utf-8")

        self.assertEqual(audit.SECURE_CREDENTIAL_HELPER, "cache --timeout=28800")
        self.assertIn(f"local secure_helper='{audit.SECURE_CREDENTIAL_HELPER}'", bootstrap)
        self.assertIn(f"helper = {audit.SECURE_CREDENTIAL_HELPER}\n", mini)
        # Nothing may demand or configure the plain-text helper again.
        self.assertNotIn('"credential.helper": "store"', source)
        self.assertNotRegex(mini, r"(?m)^\s*helper\s*=\s*store\b")

    def test_conditional_packages_are_not_flagged_missing_when_their_bootstrap_step_skips_them(self):
        audit = load_audit_module()
        with mock.patch.object(audit.shutil, "which", side_effect=lambda cmd: "/usr/bin/openlogi-agent" if cmd == "openlogi-agent" else None):
            self.assertTrue(audit.package_is_installed(audit.Package("apt", "minisign"), set()))
        with mock.patch.object(audit.shutil, "which", return_value=None):
            self.assertFalse(audit.package_is_installed(audit.Package("apt", "minisign"), set()))
            self.assertTrue(audit.package_is_installed(audit.Package("pacman", "tlp"), set()))
        with (
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/laptop-detect"),
            mock.patch.object(audit, "command_succeeds", return_value=False),
        ):
            self.assertTrue(audit.package_is_installed(audit.Package("pacman", "tlp"), set()))
        with (
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/laptop-detect"),
            mock.patch.object(audit, "command_succeeds", return_value=True),
        ):
            self.assertFalse(audit.package_is_installed(audit.Package("pacman", "tlp"), set()))

    def run_automatic_timezone_audit(
        self,
        audit,
        profile="work",
        *,
        env=None,
        platform="linux",
        has_gsettings=True,
        values=None,
        returncode=0,
    ):
        gsettings_values = values or {
            audit.GNOME_LOCATION_KEY: "true",
            audit.GNOME_AUTO_TIMEZONE_KEY: "true",
        }

        def fake_run(command, cwd=None):
            if command[:2] == ["gsettings", "get"]:
                key = (command[2], command[3])
                stdout = gsettings_values.get(key, "")
                code = returncode if isinstance(returncode, int) else returncode.get(key, 0)
                return subprocess.CompletedProcess(command, code, stdout=f"{stdout}\n" if stdout else "", stderr="")
            raise AssertionError(f"unexpected command: {command}")

        reporter = audit.Reporter()
        output = io.StringIO()
        session_env = {"XDG_CURRENT_DESKTOP": "ubuntu:GNOME"} if env is None else env
        with (
            mock.patch.object(audit.sys, "platform", platform),
            mock.patch.dict(os.environ, session_env, clear=True),
            mock.patch.object(audit.shutil, "which", return_value="/usr/bin/gsettings" if has_gsettings else None),
            mock.patch.object(audit, "run", side_effect=fake_run),
            contextlib.redirect_stdout(output),
        ):
            audit.audit_automatic_timezone(profile, reporter)
        return reporter, output.getvalue()

    def test_automatic_timezone_audit_passes_when_both_gnome_keys_are_enabled(self):
        audit = load_audit_module()
        for profile in ("ubuntu", "work"):
            with self.subTest(profile=profile):
                reporter, output = self.run_automatic_timezone_audit(audit, profile)
                self.assertEqual((reporter.issues, reporter.warnings), (0, 0))
                self.assertIn("Date and time", output)
                self.assertIn("[OK] GNOME Location Services and Automatic Time Zone are enabled.", output)

    def test_automatic_timezone_audit_reports_drift_and_narrow_fix_for_each_disabled_state(self):
        audit = load_audit_module()
        cases = (
            (
                "false",
                "false",
                "[DRIFT] GNOME Location Services and Automatic Time Zone are disabled.",
                "Fix: gsettings set org.gnome.system.location enabled true && gsettings set org.gnome.desktop.datetime automatic-timezone true",
            ),
            (
                "false",
                "true",
                "[DRIFT] GNOME Location Services is disabled, so Automatic Time Zone cannot update.",
                "Fix: gsettings set org.gnome.system.location enabled true",
            ),
            (
                "true",
                "false",
                "[DRIFT] GNOME Automatic Time Zone is disabled.",
                "Fix: gsettings set org.gnome.desktop.datetime automatic-timezone true",
            ),
        )
        for location, auto_tz, expected_drift, expected_fix in cases:
            with self.subTest(location=location, auto_tz=auto_tz):
                reporter, output = self.run_automatic_timezone_audit(
                    audit,
                    "work",
                    values={
                        audit.GNOME_LOCATION_KEY: location,
                        audit.GNOME_AUTO_TIMEZONE_KEY: auto_tz,
                    },
                )
                self.assertEqual((reporter.issues, reporter.warnings), (1, 0))
                self.assertIn(expected_drift, output)
                self.assertIn(expected_fix, output)

    def test_automatic_timezone_audit_warns_when_gsettings_is_missing_or_unreadable(self):
        audit = load_audit_module()

        reporter, output = self.run_automatic_timezone_audit(audit, "work", has_gsettings=False)
        self.assertEqual((reporter.issues, reporter.warnings), (0, 1))
        self.assertIn("[WARN]", output)
        self.assertIn("gsettings is unavailable", output)

        reporter, output = self.run_automatic_timezone_audit(audit, "work", returncode=1)
        self.assertEqual((reporter.issues, reporter.warnings), (0, 1))
        self.assertIn("[WARN] The GNOME automatic time zone settings could not be read in this session.", output)

        reporter, output = self.run_automatic_timezone_audit(
            audit,
            "work",
            values={
                audit.GNOME_LOCATION_KEY: "maybe",
                audit.GNOME_AUTO_TIMEZONE_KEY: "true",
            },
        )
        self.assertEqual((reporter.issues, reporter.warnings), (0, 1))
        self.assertIn("[WARN] The GNOME automatic time zone settings could not be read in this session.", output)

    def test_automatic_timezone_audit_skips_other_profiles_and_non_gnome_sessions(self):
        audit = load_audit_module()

        for profile in ("arch", "manjaro", "ubuntu-windows", "mac"):
            with self.subTest(profile=profile):
                reporter, output = self.run_automatic_timezone_audit(
                    audit,
                    profile,
                    values={
                        audit.GNOME_LOCATION_KEY: "false",
                        audit.GNOME_AUTO_TIMEZONE_KEY: "false",
                    },
                )
                self.assertEqual((reporter.issues, reporter.warnings), (0, 0))
                self.assertEqual(output, "")

        for env, platform in (({}, "linux"), ({"XDG_CURRENT_DESKTOP": "i3"}, "linux"), ({"XDG_CURRENT_DESKTOP": "GNOME"}, "darwin")):
            with self.subTest(env=env, platform=platform):
                reporter, output = self.run_automatic_timezone_audit(
                    audit,
                    "ubuntu",
                    env=env,
                    platform=platform,
                    values={
                        audit.GNOME_LOCATION_KEY: "false",
                        audit.GNOME_AUTO_TIMEZONE_KEY: "false",
                    },
                )
                self.assertEqual((reporter.issues, reporter.warnings), (0, 0))
                self.assertEqual(output, "")


if __name__ == "__main__":
    unittest.main()