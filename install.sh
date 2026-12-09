#!/usr/bin/env bash
set -euo pipefail

dils_script=${BASH_SOURCE[0]}
dils_directory=.
if [[ $dils_script == */* ]]; then
    dils_directory=${dils_script%/*}
fi
dils_root=$(cd -P -- "$dils_directory" && pwd)
source "$dils_root/scripts/runtime.sh"

missing=()
for program in uname getconf bash curl tar bzip2 gzip sha256sum df awk mkdir mktemp mv ln rm flock; do
    command -v "$program" >/dev/null || missing+=("$program")
done
if (("${#missing[@]}" != 0)); then
    dils_die "Missing required tools: ${missing[*]}. On Ubuntu, ask your administrator about bash, ca-certificates, curl, tar, bzip2, gzip, coreutils, libc-bin, awk and util-linux."
fi
[[ $(uname -s) == Linux && $(uname -m) == x86_64 ]] ||
    dils_die 'This installer requires 64-bit Linux on an Intel or AMD processor (x86_64).'
glibc=$(getconf GNU_LIBC_VERSION 2>/dev/null) || dils_die 'PyPy requires glibc 2.28 or later.'
if [[ $glibc =~ ^glibc\ ([0-9]+)\.([0-9]+)$ ]]; then
    (( BASH_REMATCH[1] > 2 || (BASH_REMATCH[1] == 2 && BASH_REMATCH[2] >= 28) )) ||
        dils_die "PyPy requires glibc 2.28 or later. Found $glibc."
else
    dils_die 'Could not verify glibc compatibility. PyPy requires glibc 2.28 or later.'
fi
dils_check_path "$dils_root"
dils_clean_environment

for directory in "$dils_runtime" "$dils_runtime/bin" "$dils_mamba_root" "$dils_mamba_root/envs"; do
    [[ ! -L $directory ]] || dils_die "The installation directory must not be a symbolic link: $directory"
    mkdir -p -- "$directory" || dils_die "Could not create $directory."
done
exec 9>"$dils_runtime/install.lock"
flock -n 9 || dils_die 'Another DILS installation is in progress.'
lock_file="$dils_root/envs/dils-linux-64.explicit.txt"
[[ -r $lock_file ]] || dils_die "The software version list is missing: $lock_file"
lock_hash=$(sha256sum "$lock_file")
lock_hash=${lock_hash%% *}
ready="$dils_runtime/environment.ready"
building="$dils_runtime/environment.building"
micromamba="$dils_runtime/bin/micromamba"
pypy="$dils_runtime/$dils_pypy_release/bin/pypy3"

if [[ -f $ready ]]; then
    [[ ! -L $dils_prefix ]] || dils_die 'The DILS environment must not be a symbolic link.'
    [[ $(<"$ready") == "$lock_hash" ]] ||
        dils_die 'This directory already has an environment for a different version list. Install the new version in a separate DILS directory.'
elif [[ -L $dils_prefix || ( -e $dils_prefix && ! -f $building ) ]]; then
    dils_die "An existing environment at $dils_prefix is outside this installation. Use a fresh DILS directory."
fi

if [[ ! -f $ready || ! -x $micromamba || ! -x $pypy ]]; then
    required_space=$((6 * 1024 * 1024))
    available=$(df -Pk -- "$dils_runtime" | awk 'END {print $4}')
    [[ $available =~ ^[0-9]+$ ]] && ((available >= required_space)) ||
        dils_die 'Allow at least 6 GiB free for installation. Also check your storage quota if applicable.'
fi

stage=$(mktemp -d "$dils_runtime/install.XXXXXXXX")
trap 'rm -rf -- "$stage"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
trap 'printf "DILS: Installation failed at line %s. See the error above. You can run bash install.sh again.\n" "$LINENO" >&2' ERR

# Run each supplied binary's usage path without submitting an analysis.
check_native() {
    local program=$1 usage=$2 result
    [[ -x $dils_root/bin/$program ]] || dils_die "$program is missing or cannot be executed. See the installation guide."
    result=$(cd "$stage" && "$dils_root/bin/$program" 2>&1) || true
    [[ $result == *"$usage"* ]] || dils_die "The supplied $program could not start: $result. See the installation guide."
}
check_native msnsam 'Too few command line arguments'
check_native RNAseqFGT 'version 2.0'

download() {
    local url=$1 checksum=$2 archive=$3
    curl -q --fail --location --silent --show-error --retry 2 --connect-timeout 20 \
        --proto '=https' --proto-redir '=https' \
        --output "$archive" "$url" || dils_die "Could not download $url."
    printf '%s  %s\n' "$checksum" "$archive" | sha256sum --check --status ||
        dils_die "The download failed its SHA-256 check: $url"
}

if [[ ! -x $micromamba ]]; then
    printf 'Installing Micromamba 2.10.0.\n'
    # conda-forge release metadata on api.anaconda.org/release/conda-forge/micromamba/2.10.0
    download https://conda.anaconda.org/conda-forge/linux-64/micromamba-2.10.0-0.tar.bz2 \
        9a97976244929bbae28fb1fae504e74a3e7e6d1932870e3a03321f01b7fbd07b "$stage/micromamba.tar.bz2"
    tar -xjf "$stage/micromamba.tar.bz2" -C "$stage" bin/micromamba
    mv -T -- "$stage/bin/micromamba" "$micromamba"
fi

if [[ ! -x $pypy ]]; then
    [[ ! -e $dils_runtime/$dils_pypy_release && ! -L $dils_runtime/$dils_pypy_release ]] ||
        dils_die 'The PyPy directory exists but the executable is missing. Use a fresh DILS directory.'
    printf 'Installing PyPy 8.1.1.\n'
    # Checksum published at https://pypy.org/checksums.html
    download "https://downloads.python.org/pypy/$dils_pypy_release.tar.gz" \
        19c877d8afcdf15bd7a05cb757ed7a8ad78a2f974cbbef942c3fc7b1c8586b99 "$stage/pypy.tar.gz"
    tar -xzf "$stage/pypy.tar.gz" -C "$stage"
    mv -T -- "$stage/$dils_pypy_release" "$dils_runtime/$dils_pypy_release"
fi
if [[ -L $dils_runtime/bin/pypy ]]; then
    [[ "$dils_runtime/bin/pypy" -ef $pypy ]] || dils_die 'The existing pypy link points to a different installation.'
else
    ln -s -- "../$dils_pypy_release/bin/pypy3" "$dils_runtime/bin/pypy" ||
        dils_die 'Could not create the pypy link in the DILS installation.'
fi

dils_use_runtime
if [[ ! -f $ready ]]; then
    if [[ -f $building && -d $dils_prefix ]]; then
        printf 'Starting over from the interrupted environment installation.\n'
        rm -rf -- "$dils_prefix"
    fi
    printf '%s\n' "$lock_hash" > "$building"
    printf 'Installing the DILS software versions. This can take several minutes.\n'
    printf 'pkgs_dirs:\n  - %s/pkgs\n' "$dils_mamba_root" > "$stage/condarc"
    "$micromamba" --no-env --rc-file "$stage/condarc" create --yes \
        --root-prefix "$dils_mamba_root" --prefix "$dils_prefix" --file "$lock_file"
fi

printf 'Checking the DILS installation.\n'
"$dils_prefix/bin/python" --version
"$dils_prefix/bin/snakemake" --version
"$dils_prefix/bin/streamlit" --version
"$dils_runtime/bin/pypy" --version
"$dils_prefix/bin/Rscript" --vanilla -e '
    packages <- c("abcrf", "MASS", "viridis", "tidyverse", "nnet",
                  "data.table", "ggplot2", "ggpubr", "FactoMineR")
    for (package in packages) {
        if (!requireNamespace(package, quietly = TRUE)) {
            stop(paste("Could not load the required R package", package))
        }
    }
'
printf '%s\n' "$lock_hash" > "$stage/environment.ready"
mv -T -- "$stage/environment.ready" "$ready"
rm -f -- "$building"
printf 'DILS is ready. From the DILS directory, run ./dils web or ./dils --help.\n'
