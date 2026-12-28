"""Optional package discovery, audit reporting, and --list-optional TSV output."""

from __future__ import annotations

import contextlib
import importlib.util
import io
import pathlib
import re
import sys
import unittest
from unittest import mock

REPO_ROOT = pathlib.Path(__file__).resolve().parents[1]
AUDIT_PATH = REPO_ROOT / ".local" / "scripts" / "audit_installation.py"
ANSI_ESCAPE = re.compile(r"\x1b\[[0-9;]*m")


def load_audit_module():
    spec = importlib.util.spec_from_file_location("audit_installation", AUDIT_PATH)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


class OptionalPackagesTests(unittest.TestCase):
    def setUp(self) -> None:
        self.audit = load_audit_module()

    def test_work_and_ubuntu_optional_packages_and_descriptions(self) -> None:
        work = self.audit.optional_packages(REPO_ROOT, "work")
        by_key = {(item.package.manager, item.package.name): item for item in work}

        for snap_name, is_classic in (
            ("android-studio", True),
            ("eclipse", True),
            ("flutter", True),
            ("jupyter", False),
            ("postman", False),
            ("steam", False),
        ):
            self.assertIn(("snap", snap_name), by_key)
            self.assertEqual(by_key[("snap", snap_name)].package.classic, is_classic)
            self.assertEqual(by_key[("snap", snap_name)].group, "snaps")
            self.assertTrue(by_key[("snap", snap_name)].description)

        for apt_name in ("cmatrix", "cowsay", "fortune"):
            self.assertIn(("apt", apt_name), by_key)
            self.assertEqual(by_key[("apt", apt_name)].group, "bloat")
            self.assertTrue(by_key[("apt", apt_name)].description)
        self.assertNotIn(("brew", "pipes-sh"), by_key)

        ubuntu = self.audit.optional_packages(REPO_ROOT, "ubuntu")
        ubuntu_keys = {(item.package.manager, item.package.name) for item in ubuntu}
        self.assertIn(("brew", "pipes-sh"), ubuntu_keys)
        self.assertIn(("snap", "postman"), ubuntu_keys)
        self.assertIn(("apt", "cowsay"), ubuntu_keys)

        wsl = self.audit.optional_packages(REPO_ROOT, "ubuntu-windows")
        wsl_keys = {(item.package.manager, item.package.name) for item in wsl}
        self.assertIn(("apt", "cowsay"), wsl_keys)
        self.assertIn(("brew", "pipes-sh"), wsl_keys)
        self.assertNotIn(("snap", "postman"), wsl_keys)

    def test_arch_manjaro_and_mac_exclude_already_active_packages(self) -> None:
        for profile in ("arch", "manjaro", "mac"):
            with self.subTest(profile=profile):
                active = {
                    (pkg.manager, pkg.name)
                    for pkg in self.audit.expected_packages(REPO_ROOT, profile)
                }
                optional = self.audit.optional_packages(REPO_ROOT, profile)
                self.assertTrue(optional)
                optional_keys = {(item.package.manager, item.package.name) for item in optional}
                self.assertEqual(active & optional_keys, set())

        arch_groups = {item.group for item in self.audit.optional_packages(REPO_ROOT, "arch")}
        self.assertEqual(arch_groups, {"optional", "games", "bloat"})
        mac_groups = {item.group for item in self.audit.optional_packages(REPO_ROOT, "mac")}
        self.assertEqual(mac_groups, {"optional", "bloat"})

    def test_find_uninstalled_skips_unavailable_managers_and_installed_packages(self) -> None:
        items = [
            self.audit.OptionalPackage(self.audit.Package("apt", "cowsay"), "bloat", "Cow"),
            self.audit.OptionalPackage(self.audit.Package("apt", "cmatrix"), "bloat", "Matrix"),
            self.audit.OptionalPackage(self.audit.Package("brew", "pipes-sh"), "bloat", "Pipes"),
            self.audit.OptionalPackage(self.audit.Package("snap", "postman"), "snaps", "API"),
        ]

        def fake_which(name: str):
            return "/usr/bin/" + name if name in {"dpkg-query", "snap"} else None

        def fake_installed(manager: str) -> set[str]:
            return {"cowsay"} if manager == "apt" else set()

        with (
            mock.patch.object(self.audit.shutil, "which", side_effect=fake_which),
            mock.patch.object(self.audit, "installed_package_names", side_effect=fake_installed),
        ):
            uninstalled, checked = self.audit.find_uninstalled_optional_packages(items)

        self.assertEqual(checked, 3)
        self.assertEqual(
            [(item.package.manager, item.package.name) for item in uninstalled],
            [("apt", "cmatrix"), ("snap", "postman")],
        )

    def test_audit_optional_packages_reports_notices_and_ok(self) -> None:
        items = [
            self.audit.OptionalPackage(self.audit.Package("apt", "cmatrix"), "bloat", "Matrix"),
            self.audit.OptionalPackage(self.audit.Package("apt", "fortune"), "bloat", "Quotes"),
            self.audit.OptionalPackage(
                self.audit.Package("snap", "android-studio", classic=True), "snaps", "Android IDE"
            ),
            self.audit.OptionalPackage(self.audit.Package("snap", "postman"), "snaps", "API"),
        ]

        reporter = self.audit.Reporter()
        plain = io.StringIO()
        with (
            mock.patch.object(self.audit, "optional_packages", return_value=items),
            mock.patch.object(self.audit, "find_uninstalled_optional_packages", return_value=(items, 4)),
            mock.patch.object(self.audit, "color_enabled", return_value=False),
            contextlib.redirect_stdout(plain),
        ):
            self.audit.audit_optional_packages(REPO_ROOT, "work", reporter)

        self.assertEqual((reporter.issues, reporter.warnings, reporter.notices), (0, 0, 2))
        text = plain.getvalue()
        self.assertIn("Optional packages", text)
        self.assertIn("[NOTICE] 2 optional apt package(s) are not installed:", text)
        self.assertIn("sudo apt-get install -y cmatrix fortune", text)
        self.assertIn("sudo snap install android-studio --classic", text)
        self.assertIn("sudo snap install postman", text)
        self.assertIn("make install-optional", text)

        colored = io.StringIO()
        with (
            mock.patch.object(self.audit, "optional_packages", return_value=items),
            mock.patch.object(self.audit, "find_uninstalled_optional_packages", return_value=(items, 4)),
            mock.patch.object(self.audit, "color_enabled", return_value=True),
            contextlib.redirect_stdout(colored),
        ):
            self.audit.audit_optional_packages(REPO_ROOT, "work", self.audit.Reporter())
        self.assertEqual(ANSI_ESCAPE.sub("", colored.getvalue()), text)

        ok_reporter = self.audit.Reporter()
        ok_out = io.StringIO()
        with (
            mock.patch.object(self.audit, "optional_packages", return_value=items),
            mock.patch.object(self.audit, "find_uninstalled_optional_packages", return_value=([], 4)),
            mock.patch.object(self.audit, "color_enabled", return_value=False),
            contextlib.redirect_stdout(ok_out),
        ):
            self.audit.audit_optional_packages(REPO_ROOT, "work", ok_reporter)
        self.assertEqual((ok_reporter.issues, ok_reporter.warnings, ok_reporter.notices), (0, 0, 0))
        self.assertIn("[OK] All 4 optional package(s) for work are installed.", ok_out.getvalue())

    def test_installed_optional_package_is_not_flagged_as_extra(self) -> None:
        def fake_by_hand(group: str, declared):
            if group == "apt":
                return {"apt": self.audit.Installed({"cowsay", "some-other-pkg"})}
            if group == "snap":
                return {"snap": self.audit.Installed({"postman"})}
            return None

        with (
            mock.patch.object(self.audit, "installed_by_hand", side_effect=fake_by_hand),
            mock.patch.object(self.audit, "known_extra_entries", return_value=set()),
        ):
            extras = self.audit.find_extra_packages(
                REPO_ROOT, "work", self.audit.expected_packages(REPO_ROOT, "work")
            )

        self.assertEqual(extras.found["apt"], ["some-other-pkg"])
        self.assertEqual(extras.found["snap"], [])

    def test_list_optional_outputs_plain_tsv_and_runs_no_audits(self) -> None:
        items = [
            self.audit.OptionalPackage(self.audit.Package("apt", "cmatrix"), "bloat", "Matrix\t rain"),
            self.audit.OptionalPackage(
                self.audit.Package("snap", "android-studio", classic=True), "snaps", "Android IDE"
            ),
        ]
        output = io.StringIO()
        with (
            mock.patch.object(self.audit, "optional_packages", return_value=items),
            mock.patch.object(self.audit, "find_uninstalled_optional_packages", return_value=(items, 2)),
            mock.patch.object(
                self.audit,
                "audit_optional_packages",
                mock.MagicMock(side_effect=AssertionError("audit_optional_packages must not run")),
            ),
            mock.patch.object(
                self.audit,
                "audit_packages",
                mock.MagicMock(side_effect=AssertionError("audit_packages must not run")),
            ),
            mock.patch.object(sys, "argv", ["audit_installation.py", "--profile", "work", "--list-optional"]),
            contextlib.redirect_stdout(output),
        ):
            code = self.audit.main()

        self.assertEqual(code, 0)
        self.assertEqual(
            output.getvalue(),
            "apt\tcmatrix\tbloat\tsudo apt-get install -y cmatrix\tMatrix  rain\n"
            "snap\tandroid-studio\tsnaps\tsudo snap install android-studio --classic\tAndroid IDE\n",
        )


if __name__ == "__main__":
    unittest.main()
