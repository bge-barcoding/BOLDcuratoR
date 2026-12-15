# Loads pipeline.conf and fills in defaults. Expects PIPELINE_DIR to be set.
# shellcheck shell=bash disable=SC2034

if [ ! -f "$PIPELINE_DIR/pipeline.conf" ]; then
    echo "Error: $PIPELINE_DIR/pipeline.conf not found." >&2
    echo "Copy pipeline.conf.example to pipeline.conf and edit it." >&2
    exit 1
fi
# shellcheck source=../pipeline.conf.example
source "$PIPELINE_DIR/pipeline.conf"

# Empty BOLDCURATOR_DIR means the repository this pipeline is part of
# (python/tools/snapshot_pipeline -> three levels up).
if [ -z "${BOLDCURATOR_DIR:-}" ]; then
    BOLDCURATOR_DIR="$(cd "$PIPELINE_DIR/../../.." && pwd)"
fi
