#!/bin/bash

# ==============================================================================
# Executable and Environment Resolution
# ==============================================================================

# Resolve the base conda executable. CONDA_EXE (set during conda init or activation)
# points reliably to the base installation, avoiding env-local pathing issues.
CONDA="${CONDA_EXE:-conda}"

# What a tool of the environment `$1` is run through, as the array `via`: nothing
# when that environment is the active one, else `conda run`, which takes a second
# or more each time. Further arguments are options for `conda run`.
set_via() {
    local name=$1
    shift
    via=()
    if [[ "$CONDA_DEFAULT_ENV" != "$name" ]]; then
        via=("$CONDA" run "$@" -n "$name")
    fi
}

# Default parameters
IDENTITY=0.95
COVERAGE=0.9
env=PhyloTrace
SPECIES=""
CLA_DB=""
CLA_DIR=""
CLA_VERSION=""
# Classical MLST search thresholds. Empty means "not given": the cgMLST pair is
# used instead, so the script keeps working when called without -I/-C.
CLA_IDENTITY=""
CLA_COVERAGE=""

# AMR screening configurations (abritamr / AMRFinderPlus)
AMR_ENV=""
AMR_SPECIES=""
AMR_OUT=""
# Set below: the folder of links abritamr is given (PB-129), and in it the
# database abritamr brings.
AMR_LINKS=""
AMR_DB=""

# ==============================================================================
# Helper Functions
# ==============================================================================

#' Display command-line usage and option flags.
usage() {
    echo "Usage: $0 -d <database_path> [-i <identity>] [-c <coverage>] [-e <conda_env>] [-m <cla_db_path>] [-M <cla_scheme_dir>] [-s <cla_species>] [-V <cla_version>] [-I <cla_identity>] [-C <cla_coverage>] [-A <amr_env>] [-p <amr_species>] [-o <amr_out_dir>] -- <genome_file> [<genome_file> ...]"
    exit 1
}

#' Execute pipeline steps (cgMLST, classical MLST, and AMR) for a single genome.
#'
#' @param db Path to target SQLite database.
#' @param file Path to input FASTA assembly file.
#' @param id Identity threshold for allele calling.
#' @param cov Coverage threshold for allele calling.
process_genome() {
    local db=$1
    local file=$2
    local id=$3
    local cov=$4

    # Extract isolate name from filename (strip extensions: .fna, .fasta, .fa)
    local strain_name=$(basename "$file" | sed 's/\.[^.]*$//')

    # Record start timestamp for per-strain execution duration tracking
    local strain_start=$(date +%s)

    echo "------------------------------------------------"
    echo "Processing Strain: $strain_name"
    echo "Using Database: $db"

    # --- Step 1: cgMLST Allele Calling ---
    "${typing_via[@]}" wgMLST add "$db" "$file" \
        --strain "$strain_name" \
        --identity "$id" \
        --coverage "$cov"
    local cg_rc=$?

    # pyMLST logs DONE before it has finished committing the strain, and a save
    # that fails after that point still leaves the DONE line behind. The exit
    # sentinel is printed only once the process is gone, so it is what tells
    # the app that allele calling is over and whether the save succeeded.
    echo "cgMLST exit: $cg_rc"

    # A strain pyMLST did not add (no core genes matched, already in the
    # database, any other error) never becomes an isolate, so the app stores
    # nothing for it. Classical MLST and AMR results would only be shown, not
    # kept, and the AMR screen can take minutes: skip both.
    if (( cg_rc != 0 )); then
        failed=$(( failed + 1 ))
        echo "Strain elapsed: $(( $(date +%s) - strain_start ))"
        echo "Strain finished: $(date +%H:%M:%S)"
        return
    fi

    # --- Step 2: Classical MLST (Best-Effort) ---
    # Searched at its own thresholds, not the allele-calling pair: seven loci
    # sought from one fixed reference allele each tolerate a divergent reference
    # far worse than cgMLST's thousands of loci do.
    if [[ -n "$CLA_DB" && -f "$CLA_DB" ]]; then
        local cla_out st alleles
        cla_out=$("${typing_via[@]}" claMLST search \
            -i "$CLA_IDENTITY" -c "$CLA_COVERAGE" "$CLA_DB" "$file" 2>/dev/null)
        st=$(echo "$cla_out" | awk -F'\t' 'NR==2{print $2}')
        alleles=$(echo "$cla_out" | awk -F'\t' \
            'NR==1{for (i=3;i<=NF;i++) g[i]=$i}
             NR==2{o="";for (i=3;i<=NF;i++){o=o (o==""?"":",") g[i]"="$i} print o}')
        [[ -z "$st" ]] && st="NA"
        echo "Classical MLST ST: $st"
        [[ -n "$alleles" ]] && echo "Classical MLST alleles: $alleles"
    fi

    # --- Step 3: AMR Screening (Best-Effort via abritamr / AMRFinderPlus) ---
    if [[ -n "$AMR_OUT" && -n "$AMR_ENV" ]]; then
        local amr_prefix="$AMR_OUT/$strain_name"
        local amr_cores amr_jobs
        amr_cores=$(nproc 2>/dev/null || echo 2)
        amr_jobs=$(( amr_cores - 2 ))
        (( amr_jobs < 1 )) && amr_jobs=1

        echo "AMR: screening $strain_name"
        # Run from the AMR dir: abritamr writes its logs to the working
        # directory, which is the database folder here (PB-53).
        # abritamr exits 0 when AMRFinderPlus failed, so only a written
        # amrfinder.out (a header at least) counts as a screen (PB-129).
        if [[ -n "$AMR_LINKS" ]] && mkdir -p "$amr_prefix" &&
                ln -sfn "$(realpath -- "$file")" "$AMR_LINKS/genome.fa" &&
                ln -sfn "$amr_prefix" "$AMR_LINKS/out" &&
                (cd "$AMR_OUT" && timeout -k 30 1200 "${amr_via[@]}" \
                abritamr run -c "$AMR_LINKS/genome.fa" -px "$AMR_LINKS/out" \
                ${AMR_DB:+-d "$AMR_DB"} \
                ${AMR_SPECIES:+--species "$AMR_SPECIES"} --jobs "$amr_jobs" \
                >/dev/null 2>&1 </dev/null) &&
                [[ -s "$amr_prefix/amrfinder.out" ]]; then
            echo "AMR: done $strain_name ($(( $(wc -l < "$amr_prefix/amrfinder.out") - 1 )) elements)"
        else
            echo "AMR: failed $strain_name"
        fi
    fi

    # Report completion timing sentinels
    echo "Strain elapsed: $(( $(date +%s) - strain_start ))"
    echo "Strain finished: $(date +%H:%M:%S)"
}

# ==============================================================================
# Option Parsing and Validation
# ==============================================================================

while getopts "d:i:c:e:s:m:M:V:I:C:A:p:o:" opt; do
    case "$opt" in
        d) DB_PATH="$OPTARG" ;;
        i) IDENTITY="$OPTARG" ;;
        c) COVERAGE="$OPTARG" ;;
        s) SPECIES="$OPTARG" ;;
        m) CLA_DB="$OPTARG" ;;
        M) CLA_DIR="$OPTARG" ;;
        V) CLA_VERSION="$OPTARG" ;;
        I) CLA_IDENTITY="$OPTARG" ;;
        C) CLA_COVERAGE="$OPTARG" ;;
        A) AMR_ENV="$OPTARG" ;;
        p) AMR_SPECIES="$OPTARG" ;;
        o) AMR_OUT=$(realpath -m -- "$OPTARG") ;;
        *) usage ;;
    esac
done

shift $((OPTIND - 1))

# Require database path and at least one genome input file
if [[ -z "$DB_PATH" ]] || [[ $# -eq 0 ]]; then
    echo "Error: Missing required arguments."
    usage
fi

# Classical MLST falls back to the allele-calling thresholds when it was given
# none of its own, so every later use can read the two variables unconditionally.
: "${CLA_IDENTITY:=$IDENTITY}"
: "${CLA_COVERAGE:=$COVERAGE}"

set_via "$env"
typing_via=("${via[@]}")
set_via "$AMR_ENV" --no-capture-output
amr_via=("${via[@]}")

# ==============================================================================
# Pipeline Execution Setup
# ==============================================================================

# --- Build Classical MLST Reference Database ---
# The scheme is the one stored in the PhyloTrace database: R writes its profile
# table and one allele file per locus into a private folder
# (app/logic/mlst_scheme.R), so this step only builds the reference with
# `claMLST create`. Nothing is downloaded. Which scheme it is gets recorded by
# R, not here. claMLST create matches allele files to profile columns by file
# name, and the folder holds nothing but the scheme's own locus files.
if [[ -n "$CLA_DIR" && -n "$CLA_DB" ]]; then
    echo "------------------------------------------------"
    echo "Building classical MLST reference for: ${SPECIES:-unspecified species}"

    shopt -s nullglob
    allele_files=("$CLA_DIR"/locus/*.fasta)
    shopt -u nullglob

    built=0
    if [[ ! -f "$CLA_DIR/profiles.tsv" || ${#allele_files[@]} -eq 0 ]]; then
        echo "Classical MLST: incomplete scheme files."
    elif "${typing_via[@]}" claMLST create -f \
            ${SPECIES:+-s "$SPECIES"} ${CLA_VERSION:+-V "$CLA_VERSION"} \
            "$CLA_DB" "$CLA_DIR/profiles.tsv" "${allele_files[@]}"; then
        built=1
    fi

    if [[ "$built" -eq 1 && -f "$CLA_DB" ]]; then
        echo "Classical MLST: reference built (${#allele_files[@]} loci)"
        echo "Classical MLST thresholds: identity $CLA_IDENTITY, coverage $CLA_COVERAGE"
    else
        CLA_DB=""
        echo "Classical MLST: reference build failed (skipping ST calls)"
    fi
fi

# --- Report Allele Calling Tooling Provenance ---
# pyMLST drives both allele calling and the ST search; BLAT finds the loci and
# MAFFT aligns the incomplete ones. Reported unconditionally, so a run records
# what typed it even with classical MLST and AMR screening switched off. BLAT
# prints its banner and exits non-zero when given no arguments; MAFFT reports on
# stderr.
echo "------------------------------------------------"
echo "pyMLST version: $("${typing_via[@]}" wgMLST --version 2>/dev/null | awk -F': ' '/Version/{print $2}')"
echo "BLAT version: $("${typing_via[@]}" blat 2>&1 | sed -n 's/.*BLAT v\. *\([0-9.]*\).*/\1/p' | head -1)"
echo "MAFFT version: $("${typing_via[@]}" mafft --version 2>&1 | head -1 | awk '{print $1}')"

# --- Report AMR Tooling Provenance ---
if [[ -n "$AMR_OUT" && -n "$AMR_ENV" ]]; then
    echo "------------------------------------------------"
    echo "AMR screening enabled (env: $AMR_ENV, species: ${AMR_SPECIES:-none/fallback})"
    # Importing abritamr opens its log files in the working directory too.
    amr_run() (cd "$AMR_OUT" && "${amr_via[@]}" "$@" 2>/dev/null)
    amr_db_dir=$(amr_run python -c "import abritamr, os; d = os.path.join(os.path.dirname(abritamr.__file__), 'db', 'amrfinderplus', 'data'); print(os.path.join(d, sorted(os.listdir(d))[-1]))")
    echo "AMR abritamr version: $(amr_run abritamr --version | awk '{print $NF}')"
    echo "AMR finder version: $(amr_run amrfinder --version | tr -d '\r')"
    echo "AMR database version: ${amr_db_dir##*/}"

    # abritamr hands its paths to a shell unquoted, so a space in any of them
    # breaks the screen (PB-129): it gets links without one. In /tmp, not
    # $TMPDIR, which may hold a space itself. The database link keeps the
    # release name, which abritamr checks its catalogue against.
    if AMR_LINKS=$(mktemp -d /tmp/phylotrace-amr.XXXXXX); then
        trap 'rm -rf "$AMR_LINKS"' EXIT
        if [[ -d "$amr_db_dir" ]]; then
            AMR_DB="$AMR_LINKS/${amr_db_dir##*/}"
            ln -s "$amr_db_dir" "$AMR_DB"
        fi
    fi
fi

# ==============================================================================
# Main Processing Loop
# ==============================================================================

# How many genomes pyMLST would not add. The app reads the log and knows this
# already; the exit code is for every other caller (PB-116).
failed=0

for genome_file in "$@"; do
    if [[ -f "$genome_file" ]]; then
        process_genome "$DB_PATH" "$genome_file" "$IDENTITY" "$COVERAGE"
    else
        failed=$(( failed + 1 ))
        echo "Error: File $genome_file not found."
    fi
done

echo "------------------------------------------------"
echo "Done!"
if (( failed > 0 )); then
    echo "Failed genomes: $failed"
    exit 1
fi
