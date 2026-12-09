# Shared paths for the installer and launcher.
dils_runtime="$dils_root/.dils-runtime"
dils_mamba_root="$dils_runtime/mamba"
dils_prefix="$dils_mamba_root/envs/dils"
dils_pypy_release=pypy3.12-v8.1.1-linux64

dils_die() {
    printf 'DILS: %s\n' "$*" >&2
    exit 1
}

dils_check_path() {
    [[ $1 =~ ^/[A-Za-z0-9_./-]+$ ]] ||
        dils_die "Use a DILS installation path without spaces or special characters: $1"
}

dils_clean_environment() {
    # Use the installed software even from a terminal with another environment active.
    unset "${!PYTHON@}" "${!R_LIBS@}" "${!R_PROFILE@}" "${!R_ENVIRON@}"
    unset "${!CONDA_@}" "${!SNAKEMAKE_@}" "${!_CE_@}"
    unset R_HOME R_ARCH R_DEFAULT_PACKAGES R_SCRIPT_DEFAULT_PACKAGES
    unset MAMBA_ROOT_PREFIX MAMBA_EXE LD_LIBRARY_PATH LD_PRELOAD LD_AUDIT BASH_ENV ENV
    export PYTHONNOUSERSITE=1 PYTHONDONTWRITEBYTECODE=1 R_LIBS_USER=NULL R_LIBS_SITE=NULL
}

dils_use_runtime() {
    dils_clean_environment
    export PATH="$dils_runtime/bin:$dils_prefix/bin:/usr/bin:/bin:$PATH"
}
