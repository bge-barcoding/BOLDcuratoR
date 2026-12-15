#!/bin/bash
# Step 5: create a new DRAFT version of the Zenodo record and upload the snapshot.
# Does not publish: review the draft on Zenodo and press Publish yourself.
set -euo pipefail
RUN_DIR="$1"
# shellcheck source=/dev/null
source "$RUN_DIR/run.env"
# shellcheck source=common.sh
source "$PIPELINE_DIR/steps/common.sh"

if step_done zenodo; then log "Zenodo draft already made, skipping"; exit 0; fi
[ -s "$GZ" ] && [ -s "$GZ.md5" ] || die "Compressed snapshot or its .md5 not found: $GZ"

activate_env
if [ "$ZENODO_SANDBOX" -eq 1 ]; then TOKEN_FILE="$ZENODO_SANDBOX_TOKEN_FILE"; else TOKEN_FILE="$ZENODO_TOKEN_FILE"; fi

ARGS=(--record-id "$ZENODO_RECORD_ID" --token-file "$TOKEN_FILE"
      --file "$GZ" --md5 "$(cat "$GZ.md5")"
      --version "$SNAPSHOT_DATE" --replace-glob "$REPLACE_GLOB"
      --report "$RUN_DIR/zenodo_draft.json"
      --source-id "$SNAPSHOT_ID"
      --code-commit "$(cat "$RUN_DIR/code_commit" 2>/dev/null || echo unknown)"
      --code-describe "$(cat "$RUN_DIR/code_describe" 2>/dev/null || echo unknown)")
[ "$ZENODO_SANDBOX" -eq 1 ] && ARGS+=(--sandbox)

# Note: no `set -x` here or in the Python script, so the token never reaches the logs
python "$PIPELINE_DIR/steps/zenodo_new_version.py" "${ARGS[@]}"
mark_done zenodo

# Remember this snapshot's row count for next month's verify check
if [ -s "$RUN_DIR/row_count" ] && [ "$ZENODO_SANDBOX" -eq 0 ]; then
    mkdir -p "$STATE_DIR"
    cp "$RUN_DIR/row_count" "$STATE_DIR/last_row_count"
fi

if [ "$KEEP_INTERMEDIATES" -eq 0 ]; then
    log "Removing intermediates (archive, extracted TSV, .duckdb); keeping $GZ"
    rm -rf "$ARCHIVE" "$EXTRACT_DIR" "$DB"
fi
log "Done. Review and publish the draft: $(python -c 'import json,sys; print(json.load(open(sys.argv[1]))["draft_url"])' "$RUN_DIR/zenodo_draft.json")"
