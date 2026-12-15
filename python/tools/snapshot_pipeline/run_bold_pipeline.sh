#!/bin/bash
#
# Build a BOLDcuratoR snapshot from a BOLD data package and put it on Zenodo
# as a new DRAFT version. Run this on the login node; it submits five chained
# Slurm jobs and returns straight away. It never publishes on Zenodo.
#
# Usage:
#   ./run_bold_pipeline.sh "<BOLD data package link>" <Zenodo record ID> [--sandbox] [--no-check]
#
#   Quote the link: it contains '&'.
#   The Zenodo record ID can be any version of the record (or its concept ID);
#   the new version is made from the latest published one.
#
#   --sandbox   use sandbox.zenodo.org and ZENODO_SANDBOX_TOKEN_FILE (for testing)
#   --no-check  skip the pre-flight checks (DuckDB version, Zenodo access) on
#               the login node; the build step still checks DuckDB
#
# Re-running with the same link resumes: finished steps are skipped.

set -euo pipefail

PIPELINE_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=steps/config.sh
source "$PIPELINE_DIR/steps/config.sh"

usage() { sed -n '3,19p' "$0" | sed 's/^# \{0,1\}//'; exit 1; }

SANDBOX=0
CHECK=1
POSITIONAL=()
for arg in "$@"; do
    case "$arg" in
        --sandbox) SANDBOX=1 ;;
        --no-check) CHECK=0 ;;
        -h|--help) usage ;;
        --*) echo "Unknown option: $arg" >&2; usage ;;
        *) POSITIONAL+=("$arg") ;;
    esac
done
[ "${#POSITIONAL[@]}" -eq 2 ] || usage
BOLD_URL="${POSITIONAL[0]}"
ZENODO_RECORD_ID="${POSITIONAL[1]}"

# --- Validate inputs -------------------------------------------------------
case "$BOLD_URL" in
    https://bench.boldsystems.org/index.php/API_Datapackage\?*) ;;
    *) echo "Error: expected a https://bench.boldsystems.org/index.php/API_Datapackage?... link" >&2; exit 1 ;;
esac
if [[ "$BOLD_URL" == *'"'* || "$BOLD_URL" == *[[:space:]]* ]]; then
    echo "Error: the link contains quotes or spaces; copy it again" >&2; exit 1
fi

SNAPSHOT_ID=$(sed -n 's/.*[?&]id=\([^&]*\).*/\1/p' <<<"$BOLD_URL")
if [[ ! "$SNAPSHOT_ID" =~ ^BOLD_Public\.([0-9]{2}-[A-Za-z]{3}-[0-9]{4})$ ]]; then
    echo "Error: could not read a BOLD_Public.DD-Mon-YYYY id from the link (got '$SNAPSHOT_ID')" >&2
    exit 1
fi
SNAPSHOT_DATE=$(date -d "${BASH_REMATCH[1]}" +%F) \
    || { echo "Error: could not parse the date in $SNAPSHOT_ID" >&2; exit 1; }

[[ "$ZENODO_RECORD_ID" =~ ^[0-9]+$ ]] \
    || { echo "Error: Zenodo record ID should be a number, e.g. 18611086" >&2; exit 1; }

if [ "$SANDBOX" -eq 1 ]; then TOKEN_FILE="$ZENODO_SANDBOX_TOKEN_FILE"; else TOKEN_FILE="$ZENODO_TOKEN_FILE"; fi
[ -f "$TOKEN_FILE" ] || { echo "Error: Zenodo token file not found: $TOKEN_FILE (see README)" >&2; exit 1; }
if [ -n "$(find "$TOKEN_FILE" -perm /077)" ]; then
    echo "Error: $TOKEN_FILE is readable by other users. Run: chmod 600 $TOKEN_FILE" >&2
    exit 1
fi
[ -f "$BOLDCURATOR_DIR/python/tools/build_snapshot.py" ] \
    || { echo "Error: BOLDcuratoR not found at $BOLDCURATOR_DIR (set BOLDCURATOR_DIR in pipeline.conf)" >&2; exit 1; }
[[ "${MAIL_USER:-}" == *@* ]] \
    || { echo "Error: set MAIL_USER in pipeline.conf to your email address" >&2; exit 1; }
if git -C "$BOLDCURATOR_DIR" diff --quiet HEAD -- 2>/dev/null; then :; else
    echo "Warning: $BOLDCURATOR_DIR has uncommitted changes (or isn't a git clone)." >&2
    echo "         The snapshot's provenance will say so." >&2
fi

# --- Run directory ---------------------------------------------------------
RUN_DIR="$WORK_ROOT/$SNAPSHOT_ID"
mkdir -p "$RUN_DIR/logs"
chmod 700 "$RUN_DIR"

# Link goes in a private curl config file, so it never appears on a command line
# or in Slurm's job records. Step 1 deletes it after a successful download.
umask 077
[ -f "$RUN_DIR/.done_download" ] || printf 'url = "%s"\n' "$BOLD_URL" > "$RUN_DIR/.bold_curl.cfg"
{
    printf 'PIPELINE_DIR=%q\n' "$PIPELINE_DIR"
    printf 'RUN_DIR=%q\n' "$RUN_DIR"
    printf 'SNAPSHOT_ID=%q\n' "$SNAPSHOT_ID"
    printf 'SNAPSHOT_DATE=%q\n' "$SNAPSHOT_DATE"
    printf 'ZENODO_RECORD_ID=%q\n' "$ZENODO_RECORD_ID"
    printf 'ZENODO_SANDBOX=%q\n' "$SANDBOX"
} > "$RUN_DIR/run.env"
umask 022

echo "Snapshot:      $SNAPSHOT_ID ($SNAPSHOT_DATE)"
echo "Zenodo record: $ZENODO_RECORD_ID$([ "$SANDBOX" -eq 1 ] && echo ' (SANDBOX)')"
echo "Run directory: $RUN_DIR"

# --- Pre-flight check: token works, record exists, you own it -------------
if [ "$CHECK" -eq 1 ]; then
    echo ""
    echo "Checking DuckDB version and Zenodo access..."
    if ! (
        # shellcheck source=steps/common.sh
        source "$PIPELINE_DIR/steps/common.sh"
        activate_env
        check_duckdb_pin
        args=(--record-id "$ZENODO_RECORD_ID" --token-file "$TOKEN_FILE" --check)
        [ "$SANDBOX" -eq 1 ] && args+=(--sandbox)
        python "$PIPELINE_DIR/steps/zenodo_new_version.py" "${args[@]}"
    ); then
        echo "Pre-flight check failed; nothing submitted." >&2
        exit 1
    fi
fi

# --- Submit chained jobs ---------------------------------------------------
PREV=""
submit() {
    # name partition cpus mem time script
    local dep=()
    [ -n "$PREV" ] && dep=(--dependency="afterok:$PREV" --kill-on-invalid-dep=yes)
    local mail="FAIL"
    [ "$1" = "5_zenodo" ] && mail="END,FAIL"
    PREV=$(sbatch --parsable \
        --job-name="bold_$1" --partition="$2" --cpus-per-task="$3" --mem="$4" --time="$5" \
        --output="$RUN_DIR/logs/%x_%j.out" --error="$RUN_DIR/logs/%x_%j.err" \
        --mail-user="$MAIL_USER" --mail-type="$mail" \
        "${dep[@]}" "$PIPELINE_DIR/steps/$6" "$RUN_DIR" | cut -d';' -f1)
    printf '  %-10s job %s\n' "$1" "$PREV"
}

echo ""
echo "Submitting:"
submit 1_download "$SHORT_PARTITION" 1 2G 02:00:00 01_download.sh
submit 2_extract  "$SHORT_PARTITION" 2 4G 02:00:00 02_extract.sh
submit 3_build    "$BUILD_PARTITION" "$BUILD_CPUS" "$BUILD_MEM" "$BUILD_TIME" 03_build.sh
submit 4_compress "$SHORT_PARTITION" "$COMPRESS_CPUS" 4G 02:00:00 04_compress.sh
submit 5_zenodo   "$SHORT_PARTITION" 1 2G 04:00:00 05_zenodo_draft.sh

echo ""
echo "Monitor:  squeue -u ${USER:-$(id -un)}"
echo "Logs:     $RUN_DIR/logs/"
echo "You'll get an email when step 5 finishes or any step fails."
echo "The Zenodo draft link will be in $RUN_DIR/zenodo_draft.json"
