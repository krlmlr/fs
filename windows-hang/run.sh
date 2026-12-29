#!/bin/bash
# run.sh <name> <lib> <R code>: prints and records OK, HANG or FAULT
name=$1; lib=$2; code=$3
timeout 60 Rscript --vanilla -e "library(fs, lib.loc = '$lib'); $code" > "$name.log" 2>&1
status=$?
case $status in 0) verdict=OK;; 124|137) verdict=HANG;; *) verdict="FAULT($status)";; esac
echo "$name: $verdict" | tee -a verdicts.txt
tail -5 "$name.log"
