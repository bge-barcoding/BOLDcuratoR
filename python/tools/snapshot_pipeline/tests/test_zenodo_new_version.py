"""zenodo_new_version.py against a local mock of Zenodo's deposit API.

Not part of the app's CI suite (python/tests/): the pipeline needs `requests`,
which the app does not. Run from python/ with:

    python -m pytest tools/snapshot_pipeline/tests -q
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import subprocess
import sys
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

import pytest

pytest.importorskip("requests")

SCRIPT = Path(__file__).resolve().parent.parent / "steps" / "zenodo_new_version.py"
TOKEN = "test-token-not-real"
COMMIT = "0123456789abcdef0123456789abcdef01234567"

spec = importlib.util.spec_from_file_location("zenodo_new_version", SCRIPT)
znv = importlib.util.module_from_spec(spec)
spec.loader.exec_module(znv)


class MockZenodo:
    """Just enough of the deposit API: record 200 is published, 201 is its new-version draft."""

    def __init__(self, description="<p>A snapshot of BOLD for BOLDcuratoR.</p>", bad_md5=False):
        self.calls: list[str] = []
        self.meta = {"title": "BOLDcuratoR snapshot", "version": "2026-09-11",
                     "upload_type": "dataset", "description": description}
        self.files = {
            "f1": {"id": "f1", "filename": "bold_snapshot_2026-09-11.duckdb.gz", "checksum": "md5:old"},
            "f2": {"id": "f2", "filename": "README.md", "checksum": "md5:readme"},
        }
        self.bad_md5 = bad_md5
        mock = self

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, *a):
                pass

            def reply(self, code, obj=None):
                body = json.dumps(obj).encode() if obj is not None else b""
                self.send_response(code)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

            def authed(self):
                if self.headers.get("Authorization") != f"Bearer {TOKEN}":
                    self.reply(403, {"message": "permission denied"})
                    return False
                return True

            def do_GET(self):
                mock.calls.append("GET " + self.path)
                if self.path == "/api/records/22849515/versions/latest":
                    return self.reply(200, {"id": 200})
                if not self.authed():
                    return
                if self.path == "/api/deposit/depositions/200":
                    return self.reply(200, {"id": 200, "submitted": True, "metadata": mock.meta,
                                            "files": [mock.files["f1"], mock.files["f2"]]})
                if self.path == "/api/deposit/depositions/201":
                    return self.reply(200, {"id": 201, "submitted": False, "metadata": mock.meta,
                                            "files": list(mock.files.values()),
                                            "links": {"bucket": mock.base + "/api/files/bucket"}})
                self.reply(404, {"message": "not found"})

            def do_POST(self):
                mock.calls.append("POST " + self.path)
                if not self.authed():
                    return
                if self.path == "/api/deposit/depositions/200/actions/newversion":
                    return self.reply(201, {"links": {"latest_draft": mock.base + "/api/deposit/depositions/201"}})
                self.reply(404, {"message": "not found"})

            def do_DELETE(self):
                mock.calls.append("DELETE " + self.path)
                if not self.authed():
                    return
                m = re.fullmatch(r"/api/deposit/depositions/201/files/(\w+)", self.path)
                if m and m.group(1) in mock.files:
                    del mock.files[m.group(1)]
                    return self.reply(204)
                self.reply(404, {"message": "not found"})

            def do_PUT(self):
                mock.calls.append("PUT " + self.path)
                if not self.authed():
                    return
                data = self.rfile.read(int(self.headers.get("Content-Length", 0)))
                if self.path.startswith("/api/files/bucket/"):
                    name = self.path.rsplit("/", 1)[1]
                    md5 = "0" * 32 if mock.bad_md5 else hashlib.md5(data).hexdigest()
                    mock.files["new"] = {"id": "new", "filename": name, "checksum": "md5:" + md5}
                    return self.reply(201, {"key": name, "checksum": "md5:" + md5, "size": len(data)})
                if self.path == "/api/deposit/depositions/201":
                    mock.meta = json.loads(data)["metadata"]
                    return self.reply(200, {"id": 201})
                self.reply(404, {"message": "not found"})

        self.server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        self.base = f"http://127.0.0.1:{self.server.server_address[1]}"
        threading.Thread(target=self.server.serve_forever, daemon=True).start()

    def close(self):
        self.server.shutdown()
        self.server.server_close()


@pytest.fixture
def token_file(tmp_path):
    p = tmp_path / "token"
    p.write_text(TOKEN + "\n")
    p.chmod(0o600)
    return p


@pytest.fixture
def snapshot(tmp_path):
    p = tmp_path / "bold_snapshot_2026-12-11.duckdb.gz"
    p.write_bytes(os.urandom(200_000))
    return p, hashlib.md5(p.read_bytes()).hexdigest()


def run(mock, token_file, *args):
    env = {**os.environ, "ZENODO_TEST_BASE_URL": mock.base, "NO_PROXY": "127.0.0.1", "no_proxy": "127.0.0.1"}
    return subprocess.run([sys.executable, str(SCRIPT), "--record-id", "22849515",
                           "--token-file", str(token_file), *args],
                          capture_output=True, text=True, env=env, timeout=60)


def upload_args(snapshot, tmp_path):
    path, md5 = snapshot
    return ["--file", str(path), "--md5", md5, "--version", "2026-12-11",
            "--report", str(tmp_path / "report.json"), "--source-id", "BOLD_Public.11-Dec-2026",
            "--code-commit", COMMIT, "--code-describe", "v1.4.0-3-g0123456"]


def test_new_version_draft_end_to_end(token_file, snapshot, tmp_path):
    mock = MockZenodo()
    try:
        r = run(mock, token_file, *upload_args(snapshot, tmp_path))
    finally:
        mock.close()
    assert r.returncode == 0, r.stdout + r.stderr
    # old snapshot replaced, other files kept, new one uploaded intact
    names = sorted(f["filename"] for f in mock.files.values())
    assert names == ["README.md", "bold_snapshot_2026-12-11.duckdb.gz"]
    assert mock.meta["version"] == "2026-12-11"
    assert "publication_date" in mock.meta
    # provenance added after the existing description, linking the exact commit
    desc = mock.meta["description"]
    assert desc.startswith("<p>A snapshot of BOLD")
    assert "BOLD_Public.11-Dec-2026" in desc
    assert f"/tree/{COMMIT}" in desc
    # never published
    assert not any("publish" in c for c in mock.calls)
    report = json.loads((tmp_path / "report.json").read_text())
    assert report["published"] is False and report["draft_id"] == "201"
    assert TOKEN not in r.stdout + r.stderr


def test_provenance_is_replaced_not_stacked(token_file, snapshot, tmp_path):
    old = ("<p>Intro.</p>\n<p>Snapshot provenance: built from the BOLD public data package "
           'BOLD_Public.11-Sep-2026 with BOLDcuratoR <a href="x">v1.3.0</a>.</p>')
    mock = MockZenodo(description=old)
    try:
        r = run(mock, token_file, *upload_args(snapshot, tmp_path))
    finally:
        mock.close()
    assert r.returncode == 0, r.stdout + r.stderr
    desc = mock.meta["description"]
    assert desc.count("Snapshot provenance:") == 1
    assert "BOLD_Public.11-Dec-2026" in desc and "11-Sep-2026" not in desc
    assert desc.startswith("<p>Intro.</p>")


def test_md5_mismatch_fails(token_file, snapshot, tmp_path):
    mock = MockZenodo(bad_md5=True)
    try:
        r = run(mock, token_file, *upload_args(snapshot, tmp_path))
    finally:
        mock.close()
    assert r.returncode == 1
    assert "MD5 mismatch" in r.stdout
    assert not any(c.startswith("PUT /api/deposit/") for c in mock.calls)  # metadata untouched


def test_check_changes_nothing(token_file):
    mock = MockZenodo()
    try:
        r = run(mock, token_file, "--check")
    finally:
        mock.close()
    assert r.returncode == 0, r.stdout + r.stderr
    assert "OK: token works" in r.stdout
    assert all(c.startswith("GET ") for c in mock.calls)


def test_wrong_token_fails_cleanly(tmp_path):
    bad = tmp_path / "bad_token"
    bad.write_text("wrong")
    bad.chmod(0o600)
    mock = MockZenodo()
    try:
        r = run(mock, bad, "--check")
    finally:
        mock.close()
    assert r.returncode == 1
    assert "HTTP 403" in r.stdout


@pytest.mark.skipif(sys.platform == "win32", reason="POSIX permissions")
def test_token_file_readable_by_others_is_refused(token_file):
    token_file.chmod(0o644)
    mock = MockZenodo()
    try:
        r = run(mock, token_file, "--check")
    finally:
        mock.close()
    assert r.returncode == 1
    assert "chmod 600" in r.stdout
    assert mock.calls == []


def test_provenance_without_a_commit():
    p = znv.provenance_html("BOLD_Public.11-Dec-2026", "unknown", "unknown")
    assert "code version not recorded" in p and "<a " not in p


def test_provenance_flags_dirty_tree():
    p = znv.provenance_html("BOLD_Public.11-Dec-2026", "v1.4.0-dirty", COMMIT)
    assert "uncommitted local changes" in p


def test_set_provenance_on_empty_description():
    assert znv.set_provenance("", "<p>Snapshot provenance: x.</p>") == "<p>Snapshot provenance: x.</p>"
