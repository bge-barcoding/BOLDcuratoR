#!/bin/bash
# Step 4: gzip the snapshot (pigz if available), test it, record its MD5.
set -euo pipefail
RUN_DIR="$1"
# shellcheck source=/dev/null
source "$RUN_DIR/run.env"
# shellcheck source=common.sh
source "$PIPELINE_DIR/steps/common.sh"

if step_done compress; then log "Compress already done, skipping"; exit 0; fi
[ -s "$DB" ] || die "Snapshot not found: $DB"

activate_env
THREADS="${SLURM_CPUS_PER_TASK:-$COMPRESS_CPUS}"

log "Compressing $(basename "$DB")"
if command -v pigz >/dev/null 2>&1; then
    pigz -p "$THREADS" -c "$DB" > "$GZ.part"
    pigz -t "$GZ.part"
else
    log "pigz not found; using gzip (slower)"
    gzip -c "$DB" > "$GZ.part"
    gzip -t "$GZ.part"
fi
mv "$GZ.part" "$GZ"

md5sum "$GZ" | cut -d' ' -f1 > "$GZ.md5"
{
    echo "snapshot_file: $(basename "$GZ")"
    echo "snapshot_bytes: $(stat -c%s "$GZ")"
    echo "snapshot_md5: $(cat "$GZ.md5")"
} >> "$RUN_DIR/provenance.txt"

log "Compressed to $(du -h "$GZ" | cut -f1), md5 $(cat "$GZ.md5")"
mark_done compress
