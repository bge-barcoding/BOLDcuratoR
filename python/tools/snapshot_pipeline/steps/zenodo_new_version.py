#!/usr/bin/env python3
"""Create a new DRAFT version of a Zenodo record and upload one file to it.

This script never publishes. It:
  1. finds the latest published version of the record you name,
  2. creates a new-version draft from it (or reuses one that already exists),
  3. removes files in the draft that match --replace-glob,
  4. uploads --file and checks Zenodo's MD5 against --md5,
  5. sets the draft's version and publication date, and (with --source-id)
     a "Snapshot provenance" paragraph in the description naming the BOLD
     data package and the BOLDcuratoR commit -- replacing last version's,
     not adding to it,
  6. prints (and optionally writes to --report) the link to the draft.

With --check it only confirms the token works and you can edit the record.

The token is read from a file and is never printed.
"""
from __future__ import annotations

import argparse
import fnmatch
import html
import json
import os
import re
import stat
import sys
import time
from datetime import date
from pathlib import Path
from urllib.parse import quote

import requests

PRODUCTION = "https://zenodo.org"
SANDBOX = "https://sandbox.zenodo.org"
RETRY_STATUS = {429, 500, 502, 503, 504}
CODE_REPO_URL = "https://github.com/bge-barcoding/BOLDcuratoR"
PROVENANCE_PREFIX = "Snapshot provenance:"
# Zenodo may tidy the HTML, so match loosely: any paragraph starting with the prefix
PROVENANCE_RE = re.compile(r"<p[^>]*>\s*" + re.escape(PROVENANCE_PREFIX) + r".*?</p>", re.S)


class ZenodoError(RuntimeError):
    pass


def log(msg: str) -> None:
    print(f"[{time.strftime('%F %T')}] {msg}", flush=True)


def read_token(path: str) -> str:
    p = Path(path).expanduser()
    if not p.is_file():
        raise ZenodoError(f"Token file not found: {p}")
    if p.stat().st_mode & (stat.S_IRWXG | stat.S_IRWXO):
        raise ZenodoError(f"{p} is readable by other users; run: chmod 600 {p}")
    token = p.read_text().strip()
    if not token:
        raise ZenodoError(f"Token file is empty: {p}")
    return token


class Zenodo:
    def __init__(self, base: str, token: str):
        self.base = base.rstrip("/")
        self.session = requests.Session()
        self.session.headers["Authorization"] = f"Bearer {token}"
        self.session.headers["User-Agent"] = "boldcurator-snapshot-pipeline"

    def request(self, method: str, url: str, ok=(200, 201, 202, 204), timeout=120, **kw):
        if not url.startswith("http"):
            url = self.base + url
        for attempt in range(1, 6):
            try:
                r = self.session.request(method, url, timeout=timeout, **kw)
            except (requests.ConnectionError, requests.Timeout) as e:
                if attempt == 5:
                    raise ZenodoError(f"{method} {url} failed: {e}") from e
                wait = 15 * attempt
                log(f"  network error ({e.__class__.__name__}); retrying in {wait}s")
                time.sleep(wait)
                continue
            if r.status_code in ok:
                return r
            if r.status_code in RETRY_STATUS and attempt < 5:
                wait = int(r.headers.get("Retry-After", 15 * attempt))
                log(f"  HTTP {r.status_code}; retrying in {wait}s")
                time.sleep(wait)
                continue
            raise ZenodoError(f"{method} {url} -> HTTP {r.status_code}: {r.text[:500]}")
        raise ZenodoError(f"{method} {url} failed after retries")

    # --- record lookups ---------------------------------------------------
    def latest_version_id(self, record_id: str) -> str:
        """Latest published version, from any version ID or the concept ID."""
        try:
            r = self.request("GET", f"/api/records/{record_id}/versions/latest")
            return str(r.json()["id"])
        except ZenodoError:
            r = self.request("GET", f"/api/records/{record_id}")
            return str(r.json()["id"])

    def deposition(self, dep_id: str) -> dict:
        return self.request("GET", f"/api/deposit/depositions/{dep_id}").json()

    def new_version_draft(self, latest_id: str) -> dict:
        try:
            r = self.request("POST", f"/api/deposit/depositions/{latest_id}/actions/newversion")
        except ZenodoError as e:
            raise ZenodoError(
                f"{e}\nZenodo would not create a new version. If a draft of a new version "
                "already exists, finish or discard it on Zenodo, then re-run this step."
            ) from e
        draft_link = r.json().get("links", {}).get("latest_draft")
        if not draft_link:
            raise ZenodoError("Zenodo's reply had no link to the new draft")
        draft = self.request("GET", draft_link).json()
        if draft.get("submitted"):
            raise ZenodoError(f"Expected a draft but deposition {draft.get('id')} is already published")
        return draft

    # --- files --------------------------------------------------------------
    def delete_file(self, dep_id, file_id) -> None:
        self.request("DELETE", f"/api/deposit/depositions/{dep_id}/files/{file_id}")

    def upload(self, bucket: str, path: Path, name: str) -> dict:
        size = path.stat().st_size
        url = f"{bucket}/{quote(name)}"
        for attempt in range(1, 4):
            log(f"Uploading {name} ({size / 1e9:.2f} GB), attempt {attempt}")
            t0 = time.time()
            try:
                with path.open("rb") as fh:
                    r = self.session.put(
                        url, data=fh,
                        headers={"Content-Type": "application/octet-stream"},
                        timeout=(120, None),
                    )
            except (requests.ConnectionError, requests.Timeout) as e:
                if attempt == 3:
                    raise ZenodoError(f"Upload failed: {e}") from e
                log(f"  upload interrupted ({e.__class__.__name__}); retrying in 60s")
                time.sleep(60)
                continue
            if r.status_code in (200, 201):
                secs = max(time.time() - t0, 1)
                log(f"  uploaded in {secs / 60:.1f} min ({size / secs / 1e6:.1f} MB/s)")
                return r.json()
            if r.status_code in RETRY_STATUS and attempt < 3:
                log(f"  HTTP {r.status_code}; retrying in 60s")
                time.sleep(60)
                continue
            raise ZenodoError(f"Upload -> HTTP {r.status_code}: {r.text[:500]}")
        raise ZenodoError("Upload failed after retries")


def file_name(f: dict) -> str:
    return f.get("filename") or f.get("key") or ""


def file_md5(f: dict) -> str:
    return (f.get("checksum") or "").removeprefix("md5:")


def provenance_html(source_id: str, describe: str, commit: str, repo_url: str = CODE_REPO_URL) -> str:
    """One paragraph saying which data package and which code made this snapshot."""
    src = html.escape(source_id)
    if re.fullmatch(r"[0-9a-f]{40}", commit or ""):
        label = html.escape(describe if describe and describe != "unknown" else commit[:12])
        code = (f'BOLDcuratoR <a href="{html.escape(repo_url)}/tree/{commit}">{label}</a>')
        if describe.endswith("-dirty"):
            code += " (with uncommitted local changes)"
    else:
        code = "BOLDcuratoR (code version not recorded)"
    return f"<p>{PROVENANCE_PREFIX} built from the BOLD public data package {src} with {code}.</p>"


def set_provenance(description: str, paragraph: str) -> str:
    """Replace an existing provenance paragraph, or append one."""
    description = description or ""
    if PROVENANCE_RE.search(description):
        return PROVENANCE_RE.sub(lambda _m: paragraph, description, count=1)
    return (description.rstrip() + "\n" + paragraph) if description.strip() else paragraph


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--record-id", required=True, help="any version ID of the record, or its concept ID")
    ap.add_argument("--token-file", required=True, help="file holding the Zenodo token (chmod 600)")
    ap.add_argument("--sandbox", action="store_true", help="use sandbox.zenodo.org")
    ap.add_argument("--check", action="store_true", help="only check access; change nothing")
    ap.add_argument("--file", type=Path, help="file to upload")
    ap.add_argument("--md5", help="expected MD5 of --file (hex)")
    ap.add_argument("--version", help="version string for the draft, e.g. 2026-12-11")
    ap.add_argument("--replace-glob", default="*.duckdb.gz",
                    help="remove draft files matching this pattern before uploading (default: %(default)s)")
    ap.add_argument("--report", type=Path, help="write a JSON summary here")
    ap.add_argument("--source-id", help="BOLD data package id, e.g. BOLD_Public.11-Dec-2026 "
                    "(adds a provenance paragraph to the description)")
    ap.add_argument("--code-commit", default="unknown", help="BOLDcuratoR commit the snapshot was built with")
    ap.add_argument("--code-describe", default="unknown", help="git describe of that commit, e.g. v1.4.0-3-gabc1234")
    # for testing against a mock server only
    ap.add_argument("--base-url", default=os.environ.get("ZENODO_TEST_BASE_URL"), help=argparse.SUPPRESS)
    args = ap.parse_args()

    if not args.check and not (args.file and args.md5 and args.version):
        ap.error("--file, --md5 and --version are required unless --check is given")

    base = args.base_url or (SANDBOX if args.sandbox else PRODUCTION)
    z = Zenodo(base, read_token(args.token_file))

    latest = z.latest_version_id(args.record_id)
    dep = z.deposition(latest)  # 403/404 here means the token can't edit this record
    title = dep.get("metadata", {}).get("title") or dep.get("title", "")
    log(f"Record {args.record_id}: latest published version is {latest}")
    log(f"  title:   {title}")
    log(f"  version: {dep.get('metadata', {}).get('version', '(none)')}")
    for f in dep.get("files", []):
        log(f"  file:    {file_name(f)}")

    if args.check:
        log(f"OK: token works and you can edit this record ({base})")
        return 0

    path: Path = args.file
    if not path.is_file():
        raise ZenodoError(f"File not found: {path}")
    name = path.name
    expected_md5 = args.md5.strip().lower()

    draft = z.new_version_draft(latest)
    draft_id = str(draft["id"])
    bucket = draft["links"]["bucket"]
    log(f"Draft {draft_id} ready")

    already = False
    for f in draft.get("files", []):
        fname = file_name(f)
        if fname == name and file_md5(f) == expected_md5:
            log(f"  {fname} already uploaded with the same MD5; skipping upload")
            already = True
        elif fnmatch.fnmatch(fname, args.replace_glob) or fname == name:
            log(f"  removing {fname} from the draft (carried over from the previous version)")
            z.delete_file(draft_id, f["id"])
        else:
            log(f"  keeping {fname}")

    if not already:
        info = z.upload(bucket, path, name)
        got = file_md5(info)
        if got != expected_md5:
            raise ZenodoError(f"MD5 mismatch after upload: Zenodo has {got}, expected {expected_md5}")
        log(f"  MD5 matches ({got})")

    # Set version and date. Not fatal if Zenodo rejects it: you can edit them in the draft.
    meta = z.deposition(draft_id).get("metadata", {})
    meta["version"] = args.version
    meta["publication_date"] = date.today().isoformat()
    if args.source_id:
        meta["description"] = set_provenance(
            meta.get("description", ""),
            provenance_html(args.source_id, args.code_describe, args.code_commit))
    try:
        z.request("PUT", f"/api/deposit/depositions/{draft_id}", json={"metadata": meta})
        log(f"  set version={args.version}, publication_date={meta['publication_date']}")
        if args.source_id:
            log(f"  provenance: {args.source_id}, BOLDcuratoR {args.code_describe} ({args.code_commit})")
    except ZenodoError as e:
        log(f"WARNING: could not update metadata; set version and date by hand in the draft. ({e})")

    draft_url = f"{base}/uploads/{draft_id}"
    summary = {
        "record_id": args.record_id, "previous_version_id": latest, "draft_id": draft_id,
        "draft_url": draft_url, "file": name, "md5": expected_md5, "version": args.version,
        "source_id": args.source_id, "code_commit": args.code_commit, "code_describe": args.code_describe,
        "sandbox": args.sandbox, "published": False,
    }
    if args.report:
        args.report.write_text(json.dumps(summary, indent=2) + "\n")
    log(f"Draft ready, NOT published. Review and publish here: {draft_url}")
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except ZenodoError as e:
        log(f"ERROR: {e}")
        sys.exit(1)
