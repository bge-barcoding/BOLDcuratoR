# Shared helpers, sourced by every step script. Expects RUN_DIR to be set.
# shellcheck shell=bash disable=SC2034

# shellcheck source=/dev/null
source "$RUN_DIR/run.env"
# shellcheck source=config.sh
source "$PIPELINE_DIR/steps/config.sh"

log() { printf '[%s] %s\n' "$(date '+%F %T')" "$*"; }
die() { log "ERROR: $*" >&2; exit 1; }

step_done() { [ -f "$RUN_DIR/.done_$1" ]; }
mark_done() { date '+%F %T' > "$RUN_DIR/.done_$1"; }

activate_env() {
    # conda's own scripts trip over `set -u`
    set +u
    if command -v conda >/dev/null 2>&1; then
        eval "$(conda shell.bash hook)"
    else
        local p
        for p in "$HOME/miniconda3" "$HOME/miniforge3" "$HOME/anaconda3" /opt/conda; do
            if [ -f "$p/etc/profile.d/conda.sh" ]; then
                # shellcheck source=/dev/null
                source "$p/etc/profile.d/conda.sh"
                break
            fi
        done
    fi
    conda activate "$CONDA_ENV" || { set -u; die "could not activate conda env '$CONDA_ENV'"; }
    set -u
}

# Paths shared between steps
ARCHIVE="$RUN_DIR/${SNAPSHOT_ID}.tar.gz"
EXTRACT_DIR="$RUN_DIR/extracted"
DB="$RUN_DIR/${OUTPUT_PREFIX}_${SNAPSHOT_DATE}.duckdb"
GZ="$DB.gz"
STATE_DIR="$PIPELINE_DIR/state"
