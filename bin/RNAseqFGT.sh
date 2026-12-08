#!/usr/bin/env bash
set -eu

input_fasta=$4
output_tmp=$6
output_results=$7
binpath=$8

# The executable validates FASTA format and physical line lengths.
"$binpath/RNAseqFGT" "$input_fasta" "$output_tmp"
if [[ ! -s "$output_tmp" ]]; then
    printf 'RNAseqFGT produced no results for %s\n' "$input_fasta" >&2
    exit 1
fi
cp "$output_tmp" "$output_results"
