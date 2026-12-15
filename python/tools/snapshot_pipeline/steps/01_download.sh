#!/bin/bash
# Step 1: download the BOLD data package (link read from a private curl config file)
set -euo pipefail
RUN_DIR="$1"
# Slurm runs a copy of this script, so find the pipeline via run.env
# shellcheck source=/dev/null
source "$RUN_DIR/run.env"
# shellcheck source=common.sh
source "$PIPELINE_DIR/steps/common.sh"

if step_done download; then log "Download already done, skipping"; exit 0; fi

CFG="$RUN_DIR/.bold_curl.cfg"
[ -f "$CFG" ] || die "No link file ($CFG). Re-run run_bold_pipeline.sh with a fresh BOLD link."

log "Downloading $SNAPSHOT_ID"
# -C - resumes a partial download if this step is re-run
curl --config "$CFG" --fail --location --silent --show-error \
     --retry 5 --retry-delay 30 --connect-timeout 120 \
     -C - --output "$ARCHIVE.part"

# BOLD returns an HTML page (HTTP 200) when a link has expired or isn't valid
MAGIC=$(head -c 2 "$ARCHIVE.part" | od -An -tx1 | tr -d ' \n')
if [ "$MAGIC" != "1f8b" ]; then
    log "Start of what was downloaded:"
    head -c 400 "$ARCHIVE.part" | tr -cd '[:print:]\n' >&2; echo >&2
    rm -f "$ARCHIVE.part"
    die "Download is not a gzip file. The link has probably expired: get a new one from BOLD and re-run."
fi

mv "$ARCHIVE.part" "$ARCHIVE"
rm -f "$CFG"

{
    echo "snapshot_id: $SNAPSHOT_ID"
    echo "downloaded: $(date -u '+%FT%TZ')"
    echo "archive_bytes: $(stat -c%s "$ARCHIVE")"
    echo "archive_sha256: $(sha256sum "$ARCHIVE" | cut -d' ' -f1)"
} > "$RUN_DIR/provenance.txt"

log "Downloaded $(du -h "$ARCHIVE" | cut -f1)"
mark_done download
