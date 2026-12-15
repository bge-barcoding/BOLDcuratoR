# Snapshot pipeline: BOLD data package → Zenodo draft (Slurm)

This builds and publishes the snapshot that `boldcurator fetch-snapshot`
downloads. You give it a BOLD data package link and the Zenodo record ID, and
it submits five chained Slurm jobs:

| Step | Job | What it does | Default resources |
|---|---|---|---|
| 1 | `bold_1_download` | Downloads the package. Stops with a clear message if BOLD sends a login page instead (expired link) | short, 1 CPU, 2G |
| 2 | `bold_2_extract` | Extracts only the `.tsv` and JSON metadata (skips the FASTA) | short, 2 CPU, 4G |
| 3 | `bold_3_build` | `build_snapshot.py --dry-run`, the full build, then `verify_snapshot.py` in a fresh process. Records the BOLDcuratoR commit | medium, 8 CPU, 30G |
| 4 | `bold_4_compress` | `pigz` → `bold_snapshot_YYYY-MM-DD.duckdb.gz`, integrity test, MD5 | short, 8 CPU, 4G |
| 5 | `bold_5_zenodo` | New **draft** version of the record: replaces the old `.duckdb.gz`, uploads, checks the MD5, sets version, date and a provenance line | short, 1 CPU, 2G |

**It never publishes.** You review the draft on Zenodo and press Publish.
Each job runs only if the one before it succeeded. Slurm emails you if any step
fails and when step 5 finishes.

The defaults suit the Crop Diversity HPC (gruffalo). On another Slurm cluster,
change the partition names and paths in `pipeline.conf`.

Downloading the data package still needs a person: BOLD asks you to log in and
accept its terms for each download. The pipeline starts from the link you get
after doing that.

## One-off setup

```bash
# 1. Clone the repo; the pipeline builds with the clone it is part of
git clone https://github.com/bge-barcoding/BOLDcuratoR.git /path/to/BOLDcuratoR
cd /path/to/BOLDcuratoR/python/tools/snapshot_pipeline
chmod +x run_bold_pipeline.sh steps/*.sh

# 2. Conda env (name must match CONDA_ENV in pipeline.conf)
conda create -n boldsnap -c conda-forge python=3.12 requests pigz
conda activate boldsnap
pip install -e /path/to/BOLDcuratoR/python      # brings in duckdb etc.
# ...then pin DuckDB to the version the app ships (uv.lock). A newer DuckDB
# writes files the app can't open; the pipeline refuses to build if they differ.
pip install "duckdb==$(awk '/^name = "duckdb"$/{f=1;next} f&&/^version = /{gsub(/"/,"",$3);print $3;exit}' /path/to/BOLDcuratoR/python/uv.lock)"

# 3. Zenodo token in a private file, never in the repo or config
#    Zenodo > Account > Applications > Personal access tokens:
#    scopes deposit:write and deposit:actions
mkdir -p ~/.config/zenodo && chmod 700 ~/.config/zenodo
nano ~/.config/zenodo/token                      # paste, Ctrl+O, Enter, Ctrl+X
chmod 600 ~/.config/zenodo/token

# 4. Your settings (pipeline.conf is git-ignored)
cp pipeline.conf.example pipeline.conf
nano pipeline.conf                               # at least MAIL_USER
```

If the clone sits in shared project space, make sure only people you trust
can write to it (`chmod -R go-w`). The build runs that code as you, with your
token available.

To test, make a token on <https://sandbox.zenodo.org>, save it as
`~/.config/zenodo/sandbox_token`, create a test record there and add `--sandbox`.

## Each month

1. Log in to BOLD, accept the terms and copy the data package link.
2. On the login node (not with `sbatch`, because the launcher submits the jobs itself):

```bash
cd /path/to/BOLDcuratoR/python/tools/snapshot_pipeline
./run_bold_pipeline.sh "https://bench.boldsystems.org/index.php/API_Datapackage?id=BOLD_Public.11-Dec-2026&uid=..." 22849515
```

Quote the link, because it contains `&`. 22849515 is the concept record behind
`DEFAULT_SNAPSHOT_ZENODO_DOI`; any version ID of that record works too. The new
version is always made from the latest published one. Before anything is
submitted, the launcher checks that your token works and that it can edit the
record.

3. When the completion email arrives, open the link in
   `$SCRATCH/boldcurator_snapshots/<snapshot>/zenodo_draft.json` (it is also
   at the end of the step 5 log). Check the draft and publish it.

To build with a particular release, `git checkout <tag>` in the clone first.
Don't update the clone while a run is in progress.

## Provenance

Step 3 records `git describe` and the commit of the clone it builds with.
Step 5 writes them into the draft's description as one paragraph:

> Snapshot provenance: built from the BOLD public data package
> BOLD_Public.11-Dec-2026 with BOLDcuratoR [v1.4.0](https://github.com/bge-barcoding/BOLDcuratoR/tree/…).

Each new version replaces that paragraph, so they don't pile up. If the clone
has uncommitted changes, the paragraph says so. The launcher warns you before
submitting in that case. The same details, plus the archive's sha256 and the
snapshot's MD5, are in the run's `provenance.txt`.

## If something fails

- Logs are in `$SCRATCH/boldcurator_snapshots/<snapshot>/logs/`.
- Re-run the same command. Finished steps are skipped, and a failed build
  reuses its staging database instead of ingesting again.
- **Step 1 says the link expired:** get a new link from BOLD and re-run.
- **Step 5 says Zenodo won't create a new version:** a new-version draft
  probably already exists. Finish or discard it on Zenodo, then re-run.
- **"duckdb X, but the app ships duckdb Y":** the env's DuckDB has drifted
  from `uv.lock`, usually after a `pip install` upgraded it or after the app
  moved to a new DuckDB. Run the `pip install duckdb==Y` it suggests and
  re-run. Building with a newer DuckDB produces a file the app can't open.
- **To redo one step:** delete `.done_<step>` in the run directory and re-run.

## Checks and safety

- The build uses exactly the DuckDB version the app pins in `uv.lock`, so the
  file opens in the released app. Newer DuckDB versions read it fine too.
- `verify_snapshot.py` must pass before anything is compressed or uploaded.
  After the first successful run, the row count is kept in
  `state/last_row_count` and passed to verify as `--previous-rows`. Verify
  then fails if the count falls below 98% or rises above 140% of the last one.
- Zenodo's MD5 for the uploaded file must match the local one.
- Only files matching `REPLACE_GLOB` (`*.duckdb.gz`) are removed from the new
  draft, so a README or other files in the record stay. `fetch-snapshot`
  refuses a record with more than one snapshot file.
- The BOLD link goes into a private curl config file, so it never appears in
  `ps`, `sacct` or the logs. It is deleted after a successful download.
- The token is read from its file by the Python script. It is never on a
  command line, in a job's environment or in a log, and nothing uses `set -x`.

## Sizes

About 85 GB of scratch at peak: archive ~3 GB, TSV ~34 GB, DuckDB spill
~35 GB, output ~8 GB. Intermediates are deleted after a successful upload
unless `KEEP_INTERMEDIATES=1`. If the build is slow on shared scratch and the
nodes' `$TMPDIR` holds 40+ GB, point `BUILD_TEMP_DIR` at it.

## Tests

`tests/` runs the Zenodo step against a local mock of Zenodo's API. It is not
in the app's CI, because the app doesn't depend on `requests`. From `python/`:

```bash
python -m pytest tools/snapshot_pipeline/tests -q
```
