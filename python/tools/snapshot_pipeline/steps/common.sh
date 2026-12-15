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

# The snapshot must open in the DuckDB the app ships, which uv.lock pins. A newer
# DuckDB writes a storage format that older ones can't read ("version number 69,
# but we can only read versions between 64 and 68"), so the build env must match.
# Call after activate_env.
check_duckdb_pin() {
    local lock="$BOLDCURATOR_DIR/python/uv.lock" app env
    app=$(awk '/^name = "duckdb"$/ {f=1; next} f && /^version = / {gsub(/"/, "", $3); print $3; exit}' "$lock" 2>/dev/null)
    [ -n "$app" ] || die "could not read the duckdb version pinned in $lock"
    env=$(python -c 'import duckdb; print(duckdb.__version__)') || die "duckdb is not installed in conda env '$CONDA_ENV'"
    if [ "$env" != "$app" ]; then
        die "conda env '$CONDA_ENV' has duckdb $env, but the app ships duckdb $app, which couldn't open the snapshot.
       Fix:  conda activate $CONDA_ENV && pip install duckdb==$app"
    fi
    log "duckdb $env matches the app's pinned version"
}

# Paths shared between steps
ARCHIVE="$RUN_DIR/${SNAPSHOT_ID}.tar.gz"
EXTRACT_DIR="$RUN_DIR/extracted"
DB="$RUN_DIR/${OUTPUT_PREFIX}_${SNAPSHOT_DATE}.duckdb"
GZ="$DB.gz"
STATE_DIR="$PIPELINE_DIR/state"
