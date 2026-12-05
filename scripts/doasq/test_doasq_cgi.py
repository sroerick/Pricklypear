#!/usr/bin/env python3
"""Automated test suite for pp/scripts/doasq/cgi/doasq-queue (phase-2).

Runs completely offline on Linux (no root, no OpenBSD httpd/slowcgi) by
invoking the CGI with standard CGI environment variables and exercising
every security invariant in pp/borge/doasq.borg (#phase-2 & #threat-model),
including end-to-end approval compatibility with pp/scripts/doasq/doasq-exec.
"""

import hashlib
import hmac
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import unittest

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
CGI_PATH = os.path.join(SCRIPT_DIR, "cgi", "doasq-queue")
EXEC_PATH = os.path.join(SCRIPT_DIR, "doasq-exec")
HABITAT_FACE_PATH = os.path.normpath(
    os.path.join(SCRIPT_DIR, "..", "..", "libs", "doasq", "lib.pp")
)


def sha256_hex(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def make_csrf(secret: str, action: str, rid: str) -> str:
    msg = f"doasq-csrf:{action}:{rid}".encode("utf-8")
    return hmac.new(secret.encode("utf-8"), msg, hashlib.sha256).hexdigest()


class DoasqCgiTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.mkdtemp(prefix="doasq-cgi-test-")
        self.req_dir = os.path.join(self.tmp, "requests")
        self.ok_dir = os.path.join(self.tmp, "approvals")
        self.runs_dir = os.path.join(self.tmp, "runs")
        self.audit_log = os.path.join(self.tmp, "audit.log")
        os.makedirs(self.req_dir)
        os.makedirs(self.ok_dir)
        os.makedirs(self.runs_dir)
        open(self.audit_log, "w").close()
        self.secret = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"

    def tearDown(self) -> None:
        shutil.rmtree(self.tmp, ignore_errors=True)

    def write_req(
        self,
        rid: str,
        cmd: str,
        requester: str = "hollis",
        why: str = "restart service",
        sha_override: str | None = None,
        include_sep: bool = True,
    ) -> tuple[str, str]:
        # Shell command substitution strips trailing newlines on both submit
        # and verify (see doasq and doasq-exec), so hash matches cmd.rstrip('\n').
        sha = sha_override if sha_override is not None else sha256_hex(cmd.rstrip("\n"))
        lines = [
            f"id: {rid}",
            f"requester: {requester}",
            "created: 2026-12-05T02:00:00Z",
            f"why: {why}",
            f"sha256: {sha}",
        ]
        if include_sep:
            lines.append("---")
        lines.append(cmd)
        path = os.path.join(self.req_dir, f"{rid}.req")
        with open(path, "w", encoding="utf-8") as f:
            f.write("\n".join(lines) + "\n")
        return path, sha

    def run_cgi(
        self,
        method: str = "GET",
        query: str = "",
        body: str = "",
        remote_user: str | None = "roerick",
        approver: str | None = None,
        secret: str | None = "DEFAULT",
        shell: str | None = None,
        set_content_length: bool = True,
    ) -> subprocess.CompletedProcess:
        env = {
            "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
            "DOASQ_DIR": self.tmp,
            "REQUEST_METHOD": method,
            "QUERY_STRING": query,
        }
        if remote_user is not None:
            env["REMOTE_USER"] = remote_user
        if approver is not None:
            env["DOASQ_APPROVER"] = approver
        if secret == "DEFAULT":
            env["DOASQ_CSRF_SECRET"] = self.secret
        elif secret is not None:
            env["DOASQ_CSRF_SECRET"] = secret
        if method == "POST" and set_content_length:
            env["CONTENT_LENGTH"] = str(len(body.encode("utf-8")))
        cmd = [shell, CGI_PATH] if shell else [CGI_PATH]
        return subprocess.run(
            cmd,
            input=body,
            text=True,
            capture_output=True,
            env=env,
            timeout=15,
        )

    def extract_forms(self, html: str) -> dict[str, dict[str, str]]:
        """Parse hidden inputs of each POST form keyed by action."""
        forms: dict[str, dict[str, str]] = {}
        for form_html in re.findall(r"<form\b[^>]*>.*?</form>", html, flags=re.S):
            fields = dict(
                re.findall(
                    r'<input\s+type="hidden"\s+name="([^"]+)"\s+value="([^"]*)"',
                    form_html,
                )
            )
            if "action" in fields:
                forms[fields["action"]] = fields
        return forms

    def assert_no_temp_files(self) -> None:
        leftovers = [f for f in os.listdir(self.ok_dir) if f.startswith(".tmp.")]
        self.assertEqual(leftovers, [], f"unexpected temp files left behind: {leftovers}")

    # ---- 1. Authentication & approver checks ----

    def test_unauthenticated_get_and_post_refused(self) -> None:
        rid = "20261205T010101-hollis-aaaa"
        self.write_req(rid, "echo hi")
        tok = make_csrf(self.secret, "approve", rid)

        for ru in (None, ""):
            r_get = self.run_cgi("GET", f"id={rid}", remote_user=ru)
            self.assertNotEqual(r_get.returncode, 0)
            self.assertIn("Status: 401 Unauthorized", r_get.stdout)
            self.assertIn("not authenticated", r_get.stdout)

            r_post = self.run_cgi(
                "POST",
                body=f"action=approve&id={rid}&token={tok}",
                remote_user=ru,
            )
            self.assertNotEqual(r_post.returncode, 0)
            self.assertIn("Status: 401 Unauthorized", r_post.stdout)
            self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid}.ok")))

    def test_wrong_remote_user_refused_and_escaped(self) -> None:
        rid = "20261205T010102-hollis-bbbb"
        self.write_req(rid, "echo hi")
        tok = make_csrf(self.secret, "approve", rid)

        r_get = self.run_cgi("GET", f"id={rid}", remote_user="hollis")
        self.assertNotEqual(r_get.returncode, 0)
        self.assertIn("Status: 403 Forbidden", r_get.stdout)
        self.assertIn("not the approver", r_get.stdout)

        r_post = self.run_cgi(
            "POST",
            body=f"action=approve&id={rid}&token={tok}",
            remote_user="hollis",
        )
        self.assertNotEqual(r_post.returncode, 0)
        self.assertIn("Status: 403 Forbidden", r_post.stdout)
        self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid}.ok")))

        # XSS payload in REMOTE_USER must be escaped in the refusal HTML
        xss_user = '<script>alert("x")</script>'
        r_xss = self.run_cgi("GET", remote_user=xss_user)
        self.assertNotEqual(r_xss.returncode, 0)
        self.assertNotIn("<script>", r_xss.stdout)
        self.assertIn("&lt;script&gt;alert(&quot;x&quot;)&lt;/script&gt;", r_xss.stdout)

    def test_custom_doasq_approver_env(self) -> None:
        rid = "20261205T010103-hollis-cccc"
        self.write_req(rid, "echo ok")
        r_denied = self.run_cgi("GET", f"id={rid}", remote_user="roerick", approver="alice")
        self.assertNotEqual(r_denied.returncode, 0)
        self.assertIn("Status: 403 Forbidden", r_denied.stdout)

        r_ok = self.run_cgi("GET", f"id={rid}", remote_user="alice", approver="alice")
        self.assertEqual(r_ok.returncode, 0)
        self.assertIn("authenticated as alice", r_ok.stdout)

    def test_disallowed_http_method_refused(self) -> None:
        r = self.run_cgi("DELETE", query="id=anything")
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("Status: 405 Method Not Allowed", r.stdout)

    # ---- 2. GET rendering, XSS escaping, and read-only enforcement ----

    def test_get_escapes_xss_and_renders_full_command(self) -> None:
        rid = "20261205T010201-hollis-1111"
        xss_cmd = (
            "echo '<script>alert(1)</script>' && printf \"%s\" \"a&b\" 'c>d'\n"
            "---\n"
            "echo 'second line after triple-dash'"
        )
        xss_why = 'deploy <img src=x onerror="alert(1)"> & \'check\''
        xss_who = 'hollis<b>"x"</b>'
        self.write_req(rid, xss_cmd, requester=xss_who, why=xss_why)

        # List view escapes requester and why
        r_list = self.run_cgi("GET")
        self.assertEqual(r_list.returncode, 0, r_list.stderr)
        self.assertNotIn("<img ", r_list.stdout)
        self.assertNotIn("<b>\"x\"</b>", r_list.stdout)
        self.assertIn("&lt;img src=x onerror=&quot;alert(1)&quot;&gt;", r_list.stdout)
        self.assertIn("&#39;check&#39;", r_list.stdout)
        self.assertIn("hollis&lt;b&gt;&quot;x&quot;&lt;/b&gt;", r_list.stdout)

        # Detail view escapes full command text and renders both forms
        r_det = self.run_cgi("GET", f"id={rid}")
        self.assertEqual(r_det.returncode, 0, r_det.stderr)
        self.assertIn("viewport", r_det.stdout)
        self.assertNotIn("<script>alert(1)</script>", r_det.stdout)
        self.assertIn("&lt;script&gt;alert(1)&lt;/script&gt;", r_det.stdout)
        self.assertIn("&amp;&amp;", r_det.stdout)
        self.assertIn("&quot;a&amp;b&quot;", r_det.stdout)
        self.assertIn("&#39;c&gt;d&#39;", r_det.stdout)
        self.assertIn("second line after triple-dash", r_det.stdout)

        forms = self.extract_forms(r_det.stdout)
        self.assertIn("approve", forms)
        self.assertIn("reject", forms)
        self.assertEqual(forms["approve"]["id"], rid)
        self.assertEqual(forms["reject"]["id"], rid)
        self.assertEqual(forms["approve"]["token"], make_csrf(self.secret, "approve", rid))
        self.assertEqual(forms["reject"]["token"], make_csrf(self.secret, "reject", rid))
        self.assertNotEqual(forms["approve"]["token"], forms["reject"]["token"])

    def test_get_ignores_query_mutations(self) -> None:
        rid = "20261205T010202-hollis-2222"
        self.write_req(rid, "echo safe")
        tok_app = make_csrf(self.secret, "approve", rid)
        tok_rej = make_csrf(self.secret, "reject", rid)

        for qs in (
            f"action=approve&id={rid}",
            f"action=approve&id={rid}&token={tok_app}",
            f"id={rid}&action=approve&token={tok_app}",
            f"action=reject&id={rid}&token={tok_rej}",
        ):
            r = self.run_cgi("GET", query=qs)
            self.assertEqual(r.returncode, 0, f"GET {qs} failed: {r.stdout} {r.stderr}")
            self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid}.ok")))
            self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid}.rejected")))

    # ---- 3. CSRF enforcement ----

    def test_post_csrf_missing_wrong_cross_action_cross_id_refused(self) -> None:
        rid1 = "20261205T010301-hollis-3331"
        rid2 = "20261205T010302-hollis-3332"
        self.write_req(rid1, "echo one")
        self.write_req(rid2, "echo two")

        tok_app_1 = make_csrf(self.secret, "approve", rid1)
        tok_rej_1 = make_csrf(self.secret, "reject", rid1)
        tok_app_2 = make_csrf(self.secret, "approve", rid2)
        tampered = ("0" if tok_app_1[0] != "0" else "1") + tok_app_1[1:]

        cases = [
            ("missing token", f"action=approve&id={rid1}"),
            ("empty token", f"action=approve&id={rid1}&token="),
            ("short token", f"action=approve&id={rid1}&token=deadbeef"),
            ("tampered token", f"action=approve&id={rid1}&token={tampered}"),
            ("wrong secret", f"action=approve&id={rid1}&token={make_csrf('other-secret', 'approve', rid1)}"),
            ("cross-action reject->approve", f"action=approve&id={rid1}&token={tok_rej_1}"),
            ("cross-action approve->reject", f"action=reject&id={rid1}&token={tok_app_1}"),
            ("cross-id rid2->rid1", f"action=approve&id={rid1}&token={tok_app_2}"),
        ]
        for label, body in cases:
            with self.subTest(label=label):
                r = self.run_cgi("POST", body=body)
                self.assertNotEqual(r.returncode, 0, f"{label} unexpectedly succeeded")
                self.assertIn("Status: 403 Forbidden", r.stdout)
                self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid1}.ok")))
                self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid1}.rejected")))

    def test_csrf_secret_from_file_and_missing_secret_refused(self) -> None:
        rid = "20261205T010303-hollis-3333"
        self.write_req(rid, "echo secret-file")
        file_secret = "f" * 64
        tok = make_csrf(file_secret, "approve", rid)

        # Without env or .csrf-secret file -> refused
        r_no_sec = self.run_cgi(
            "POST", body=f"action=approve&id={rid}&token={tok}", secret=None
        )
        self.assertNotEqual(r_no_sec.returncode, 0)
        self.assertIn("no CSRF secret configured", r_no_sec.stdout)
        self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid}.ok")))

        # Write approvals/.csrf-secret and retry without env override -> succeeds
        sec_path = os.path.join(self.ok_dir, ".csrf-secret")
        with open(sec_path, "w", encoding="utf-8") as f:
            f.write(file_secret + "\n")
        os.chmod(sec_path, 0o600)

        r_ok = self.run_cgi(
            "POST", body=f"action=approve&id={rid}&token={tok}", secret=None
        )
        self.assertEqual(r_ok.returncode, 0, r_ok.stdout + r_ok.stderr)
        self.assertTrue(os.path.exists(os.path.join(self.ok_dir, f"{rid}.ok")))

    # ---- 4. Request ID validation & path traversal ----

    def test_path_traversal_and_bad_ids_refused(self) -> None:
        bad_ids = [
            "../etc/passwd",
            "../../etc/shadow",
            "..",
            ".",
            ".csrf-secret",
            "foo/bar",
            "foo..bar",
            "%2e%2e%2fetc%2fpasswd",
            "bad id",
            "bad;id",
            "",
        ]
        for bad in bad_ids:
            with self.subTest(bad_id=bad):
                r_get = self.run_cgi("GET", query=f"id={bad}")
                self.assertNotEqual(r_get.returncode, 0, f"GET bad id {bad!r} accepted")
                self.assertIn("Status: 400 Bad Request", r_get.stdout)
                self.assertIn("bad id", r_get.stdout)

                tok = make_csrf(self.secret, "approve", bad)
                r_post = self.run_cgi("POST", body=f"action=approve&id={bad}&token={tok}")
                self.assertNotEqual(r_post.returncode, 0, f"POST bad id {bad!r} accepted")
                self.assertIn("Status: 400 Bad Request", r_post.stdout)
                self.assertIn("bad id", r_post.stdout)

        # Symlink in requests/ must also be refused
        real_path, _ = self.write_req("real-req", "echo real")
        link_id = "symlink-req"
        os.symlink(real_path, os.path.join(self.req_dir, f"{link_id}.req"))
        tok = make_csrf(self.secret, "approve", link_id)
        r_sym = self.run_cgi("POST", body=f"action=approve&id={link_id}&token={tok}")
        self.assertNotEqual(r_sym.returncode, 0)
        self.assertIn("Status: 404 Not Found", r_sym.stdout)

        # Valid id with a non-leading, non-doubled dot is accepted
        dot_id = "req.2026_1-ok"
        self.write_req(dot_id, "echo dotted")
        r_dot = self.run_cgi("GET", query=f"id={dot_id}")
        self.assertEqual(r_dot.returncode, 0, r_dot.stdout)

    def test_duplicate_or_unknown_post_params_refused(self) -> None:
        rid = "20261205T010401-hollis-4444"
        self.write_req(rid, "echo params")
        tok = make_csrf(self.secret, "approve", rid)

        r_dup = self.run_cgi(
            "POST", body=f"action=approve&action=reject&id={rid}&token={tok}"
        )
        self.assertNotEqual(r_dup.returncode, 0)
        self.assertIn("duplicate action", r_dup.stdout)

        r_unk = self.run_cgi(
            "POST", body=f"action=execute&id={rid}&token={make_csrf(self.secret, 'execute', rid)}"
        )
        self.assertNotEqual(r_unk.returncode, 0)
        self.assertIn("unknown action", r_unk.stdout)

    # ---- 5. SHA-256 tamper detection ----

    def test_tampered_request_bytes_refused(self) -> None:
        rid = "20261205T010501-hollis-5555"
        path, orig_sha = self.write_req(rid, "echo benign")
        # Tamper with command bytes after filing while keeping old sha256 header
        with open(path, "a", encoding="utf-8") as f:
            f.write("echo pwned\n")

        # GET detail warns and omits approval form
        r_get = self.run_cgi("GET", query=f"id={rid}")
        self.assertEqual(r_get.returncode, 0)
        self.assertIn("TAMPERED", r_get.stdout)
        self.assertEqual(self.extract_forms(r_get.stdout), {})

        # POST approve refused
        tok_app = make_csrf(self.secret, "approve", rid)
        r_post = self.run_cgi("POST", body=f"action=approve&id={rid}&token={tok_app}")
        self.assertNotEqual(r_post.returncode, 0)
        self.assertIn("Status: 409 Conflict", r_post.stdout)
        self.assertIn("sha mismatch", r_post.stdout)
        self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid}.ok")))

        # Request without '---' separator is also refused
        rid_nosep = "20261205T010502-hollis-5556"
        self.write_req(rid_nosep, "echo nosep", include_sep=False)
        r_nosep = self.run_cgi(
            "POST",
            body=f"action=approve&id={rid_nosep}&token={make_csrf(self.secret, 'approve', rid_nosep)}",
        )
        self.assertNotEqual(r_nosep.returncode, 0)
        self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid_nosep}.ok")))

        # Spoofed sha256: line inside command body must not override header sha256
        rid_spoof = "20261205T010503-hollis-5557"
        spoof_cmd = f"echo hi\nsha256: {orig_sha}"
        self.write_req(rid_spoof, spoof_cmd, sha_override="0" * 64)
        r_spoof = self.run_cgi(
            "POST",
            body=f"action=approve&id={rid_spoof}&token={make_csrf(self.secret, 'approve', rid_spoof)}",
        )
        self.assertNotEqual(r_spoof.returncode, 0)
        self.assertIn("sha mismatch", r_spoof.stdout)

    # ---- 6. Valid approve, doasq-exec compatibility, and one-shot ----

    def test_valid_approve_doasq_exec_compat_and_one_shot(self) -> None:
        rid = "20261205T010601-hollis-6666"
        cmd = "printf 'hello-from-doasq-phase2\\n'"
        _, expected_sha = self.write_req(rid, cmd, why="smoke command")

        # 1. GET form and extract approve CSRF token
        r_get = self.run_cgi("GET", query=f"id={rid}")
        self.assertEqual(r_get.returncode, 0, r_get.stderr)
        forms = self.extract_forms(r_get.stdout)
        app_form = forms["approve"]

        # 2. POST approve using rendered form fields
        post_body = (
            f"action={app_form['action']}&id={app_form['id']}&token={app_form['token']}"
        )
        r_post = self.run_cgi("POST", body=post_body)
        self.assertEqual(r_post.returncode, 0, r_post.stdout + r_post.stderr)
        self.assertIn(f"approved {rid}", r_post.stdout)
        self.assert_no_temp_files()

        # 3. Verify .ok file permissions and exact doasq-exec format
        ok_path = os.path.join(self.ok_dir, f"{rid}.ok")
        self.assertTrue(os.path.isfile(ok_path))
        mode = stat.S_IMODE(os.stat(ok_path).st_mode)
        self.assertEqual(mode, 0o600, f"expected 0600 on .ok, got {oct(mode)}")
        with open(ok_path, encoding="utf-8") as f:
            ok_text = f.read()
        self.assertIn("approved-by: roerick (via web, roerick)\n", ok_text)
        self.assertRegex(ok_text, r"approved-at: \d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}Z\n")
        self.assertIn(f"sha256: {expected_sha}\n", ok_text)

        # 4. Second POST approve on same id is refused (one-shot)
        r_dup = self.run_cgi("POST", body=post_body)
        self.assertNotEqual(r_dup.returncode, 0)
        self.assertIn("Status: 409 Conflict", r_dup.stdout)
        self.assertIn("already approved", r_dup.stdout)

        # 5. POST reject on already-approved id is refused
        rej_tok = make_csrf(self.secret, "reject", rid)
        r_rej = self.run_cgi("POST", body=f"action=reject&id={rid}&token={rej_tok}")
        self.assertNotEqual(r_rej.returncode, 0)
        self.assertIn("Status: 409 Conflict", r_rej.stdout)
        self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid}.rejected")))

        # 6. Run a temp-dir-pointed copy of the REAL doasq-exec against this .ok
        with open(EXEC_PATH, encoding="utf-8") as f:
            exec_src = f.read()
        self.assertIn('DOASQ_DIR="/var/doasq"', exec_src)
        patched_exec = os.path.join(self.tmp, "doasq-exec-test")
        with open(patched_exec, "w", encoding="utf-8") as f:
            f.write(exec_src.replace('DOASQ_DIR="/var/doasq"', f'DOASQ_DIR="{self.tmp}"', 1))
        os.chmod(patched_exec, 0o755)

        r_exec = subprocess.run(
            [patched_exec, rid],
            text=True,
            capture_output=True,
            timeout=15,
        )
        self.assertEqual(r_exec.returncode, 0, r_exec.stdout + r_exec.stderr)
        self.assertFalse(os.path.exists(ok_path))
        self.assertTrue(os.path.isfile(os.path.join(self.ok_dir, f"{rid}.used")))
        with open(os.path.join(self.runs_dir, f"{rid}.out"), encoding="utf-8") as f:
            self.assertEqual(f.read(), "hello-from-doasq-phase2\n")
        with open(self.audit_log, encoding="utf-8") as f:
            audit = f.read()
        self.assertIn(f"id={rid}", audit)
        self.assertIn("approved-by=roerick (via web, roerick)", audit)
        self.assertIn("rc=0", audit)

        # 7. Second doasq-exec run refused (one-shot consumed)
        r_exec2 = subprocess.run(
            [patched_exec, rid], text=True, capture_output=True, timeout=15
        )
        self.assertNotEqual(r_exec2.returncode, 0)

        # 8. CGI refuses re-approval and rejection of .used request
        r_reapp = self.run_cgi("POST", body=post_body)
        self.assertNotEqual(r_reapp.returncode, 0)
        self.assertIn("already used", r_reapp.stdout)

        r_rerej = self.run_cgi("POST", body=f"action=reject&id={rid}&token={rej_tok}")
        self.assertNotEqual(r_rerej.returncode, 0)
        self.assertIn("already used", r_rerej.stdout)

    # ---- 7. Valid reject prevents later approval ----

    def test_valid_reject_prevents_later_approval(self) -> None:
        rid = "20261205T010701-hollis-7777"
        _, expected_sha = self.write_req(rid, "echo do-not-run")

        r_get = self.run_cgi("GET", query=f"id={rid}")
        self.assertEqual(r_get.returncode, 0)
        rej_form = self.extract_forms(r_get.stdout)["reject"]

        # Valid POST reject using rendered form token
        rej_body = (
            f"action={rej_form['action']}&id={rej_form['id']}&token={rej_form['token']}"
        )
        r_rej = self.run_cgi("POST", body=rej_body)
        self.assertEqual(r_rej.returncode, 0, r_rej.stdout + r_rej.stderr)
        self.assertIn(f"rejected {rid}", r_rej.stdout)
        self.assert_no_temp_files()

        rej_path = os.path.join(self.ok_dir, f"{rid}.rejected")
        self.assertTrue(os.path.isfile(rej_path))
        with open(rej_path, encoding="utf-8") as f:
            rej_text = f.read()
        self.assertIn("rejected-by: roerick (via web, roerick)\n", rej_text)
        self.assertIn(f"sha256: {expected_sha}\n", rej_text)

        # GET now shows rejected and no approval form
        r_get2 = self.run_cgi("GET", query=f"id={rid}")
        self.assertEqual(r_get2.returncode, 0)
        self.assertIn("<b>rejected</b>", r_get2.stdout)
        self.assertEqual(self.extract_forms(r_get2.stdout), {})

        # Later POST approve MUST be refused
        app_tok = make_csrf(self.secret, "approve", rid)
        r_app = self.run_cgi("POST", body=f"action=approve&id={rid}&token={app_tok}")
        self.assertNotEqual(r_app.returncode, 0)
        self.assertIn("Status: 409 Conflict", r_app.stdout)
        self.assertIn("already rejected", r_app.stdout)
        self.assertFalse(os.path.exists(os.path.join(self.ok_dir, f"{rid}.ok")))

        # Second POST reject also refused
        r_rej2 = self.run_cgi("POST", body=rej_body)
        self.assertNotEqual(r_rej2.returncode, 0)
        self.assertIn("already rejected", r_rej2.stdout)

    # ---- 8. Cross-shell portability (/bin/ksh and /bin/sh) ----

    def test_runs_cleanly_under_ksh_and_posix_sh(self) -> None:
        for idx, sh in enumerate(("/bin/ksh", "/bin/sh")):
            if not os.path.exists(sh):
                continue
            with self.subTest(shell=sh):
                rid = f"20261205T01080{idx}-hollis-888{idx}"
                self.write_req(rid, f"echo shell-{idx}")
                r_get = self.run_cgi("GET", query=f"id={rid}", shell=sh)
                self.assertEqual(r_get.returncode, 0, r_get.stderr)
                self.assertEqual(r_get.stderr, "", f"unexpected stderr under {sh}: {r_get.stderr}")
                form = self.extract_forms(r_get.stdout)["approve"]
                r_post = self.run_cgi(
                    "POST",
                    body=f"action=approve&id={form['id']}&token={form['token']}",
                    shell=sh,
                )
                self.assertEqual(r_post.returncode, 0, r_post.stdout + r_post.stderr)
                self.assertEqual(r_post.stderr, "", f"unexpected stderr under {sh}: {r_post.stderr}")
                self.assertTrue(os.path.isfile(os.path.join(self.ok_dir, f"{rid}.ok")))

    # ---- 9. Habitat face link ----

    def test_habitat_face_links_to_cgi_queue(self) -> None:
        with open(HABITAT_FACE_PATH, encoding="utf-8") as f:
            src = f.read()
        self.assertIn("/cgi-bin/doasq-queue", src)


if __name__ == "__main__":
    unittest.main(verbosity=2)
