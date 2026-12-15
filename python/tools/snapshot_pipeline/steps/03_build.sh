#!/bin/bash
# Step 3: header check, build the DuckDB snapshot, then verify it in a fresh process.
set -euo pipefail
RUN_DIR="$1"
# shellcheck source=/dev/null
source "$RUN_DIR/run.env"
# shellcheck source=common.sh
source "$PIPELINE_DIR/steps/common.sh"

if step_done build; then log "Build already done, skipping"; exit 0; fi
TSV=$(cat "$RUN_DIR/tsv_path")
[ -s "$TSV" ] || die "TSV not found: $TSV"

activate_env
check_duckdb_pin
TOOLS="$BOLDCURATOR_DIR/python/tools"
THREADS="${SLURM_CPUS_PER_TASK:-$BUILD_CPUS}"
TEMP="${BUILD_TEMP_DIR:-$RUN_DIR/duckdb_tmp}"
mkdir -p "$TEMP"

# Record which BOLDcuratoR code builds this snapshot (goes into the Zenodo draft)
CODE_COMMIT=$(git -C "$BOLDCURATOR_DIR" rev-parse HEAD 2>/dev/null || echo unknown)
CODE_DESCRIBE=$(git -C "$BOLDCURATOR_DIR" describe --tags --always --dirty 2>/dev/null || echo unknown)
echo "$CODE_COMMIT" > "$RUN_DIR/code_commit"
echo "$CODE_DESCRIBE" > "$RUN_DIR/code_describe"
{
    echo "boldcurator_version: $CODE_DESCRIBE"
    echo "boldcurator_commit: $CODE_COMMIT"
} >> "$RUN_DIR/provenance.txt"
log "BOLDcuratoR $CODE_DESCRIBE (commit $CODE_COMMIT)"

log "Header check"
python "$TOOLS/build_snapshot.py" --tsv "$TSV" --dry-run --marker "$MARKER"

ARGS=(--tsv "$TSV" --out "$DB" --marker "$MARKER"
      --memory-limit "$DUCKDB_MEMORY" --threads "$THREADS"
      --temp-dir "$TEMP" --snapshot-id "$SNAPSHOT_DATE"
      --no-progress --overwrite)
# A failed earlier attempt leaves its staging database; reuse it to skip the ingest
if [ -e "$DB.staging" ]; then
    log "Found staging database from an earlier attempt; reusing it"
    ARGS+=(--reuse-staging)
fi
rm -f "$DB.wal"

log "Building snapshot with $THREADS threads, DuckDB memory limit $DUCKDB_MEMORY"
python "$TOOLS/build_snapshot.py" "${ARGS[@]}"

log "Verifying in a fresh process"
VERIFY=(--snapshot "$DB")
if [ -z "$PREVIOUS_ROWS" ] && [ -s "$STATE_DIR/last_row_count" ]; then
    PREVIOUS_ROWS=$(cat "$STATE_DIR/last_row_count")
fi
if [ -n "$PREVIOUS_ROWS" ]; then
    log "Checking row count against previous snapshot ($PREVIOUS_ROWS rows)"
    VERIFY+=(--previous-rows "$PREVIOUS_ROWS")
fi
python "$TOOLS/verify_snapshot.py" "${VERIFY[@]}" \
    || die "verify_snapshot.py reported failures: do not publish this file"

log "Snapshot metadata:"
python - "$DB" "$RUN_DIR/row_count" <<'EOF' || log "(could not read _meta table; not fatal)"
import sys, duckdb
con = duckdb.connect(sys.argv[1], read_only=True)
meta = dict(con.execute("select key, value from _meta").fetchall())
for k in ("snapshot_id", "source_file", "row_count", "sequence_count", "taxon_count", "bin_count", "partial_build"):
    print(f"  {k}: {meta.get(k, '')}")
open(sys.argv[2], "w").write(meta.get("row_count", "") + "\n")
EOF

rm -rf "${TEMP:?}"
log "Built $(du -h "$DB" | cut -f1)"
mark_done build
