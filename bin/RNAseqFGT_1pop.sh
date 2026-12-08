#!/usr/bin/env bash
set -eu

input_fasta=$3
output_tmp=$5
output_results=$6
binpath=$7

# The executable validates FASTA format and physical line lengths.
"$binpath/RNAseqFGT" "$input_fasta" "$output_tmp"
if [[ ! -s "$output_tmp" ]]; then
    printf 'RNAseqFGT produced no results for %s\n' "$input_fasta" >&2
    exit 1
fi
cp "$output_tmp" "$output_results"
