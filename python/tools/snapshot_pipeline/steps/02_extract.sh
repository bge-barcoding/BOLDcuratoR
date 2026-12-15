#!/bin/bash
# Step 2: extract the TSV (and small JSON metadata files) from the data package.
# The FASTA and anything else in the archive are skipped to save time and space.
set -euo pipefail
RUN_DIR="$1"
# shellcheck source=/dev/null
source "$RUN_DIR/run.env"
# shellcheck source=common.sh
source "$PIPELINE_DIR/steps/common.sh"

if step_done extract; then log "Extract already done, skipping"; exit 0; fi
[ -f "$ARCHIVE" ] || die "Archive not found: $ARCHIVE"

log "Listing archive contents"
mapfile -t MEMBERS < <(tar -tzf "$ARCHIVE" | grep -E '\.(tsv|tsv\.gz|json)$' || true)
printf '  %s\n' "${MEMBERS[@]}"
TSV_MEMBERS=()
for m in "${MEMBERS[@]}"; do
    case "$m" in *.tsv|*.tsv.gz) TSV_MEMBERS+=("$m") ;; esac
done
[ "${#TSV_MEMBERS[@]}" -eq 1 ] \
    || die "Expected exactly one .tsv in the archive, found ${#TSV_MEMBERS[@]}. Contents: $(tar -tzf "$ARCHIVE" | head -20 | tr '\n' ' ')"

rm -rf "$EXTRACT_DIR"
mkdir -p "$EXTRACT_DIR"
log "Extracting ${#MEMBERS[@]} file(s)"
tar -xzf "$ARCHIVE" -C "$EXTRACT_DIR" "${MEMBERS[@]}"

TSV="$EXTRACT_DIR/${TSV_MEMBERS[0]}"
# The builder reads .tsv 3-4x faster than .tsv.gz
if [[ "$TSV" == *.gz ]]; then
    log "Decompressing $(basename "$TSV")"
    if command -v pigz >/dev/null 2>&1; then pigz -d -p "${SLURM_CPUS_PER_TASK:-2}" "$TSV"; else gunzip "$TSV"; fi
    TSV="${TSV%.gz}"
fi
[ -s "$TSV" ] || die "Extracted TSV is missing or empty: $TSV"

echo "$TSV" > "$RUN_DIR/tsv_path"
log "TSV ready: $TSV ($(du -h "$TSV" | cut -f1))"
mark_done extract
