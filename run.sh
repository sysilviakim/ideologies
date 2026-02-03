#!/usr/bin/env bash
# Run the full analysis pipeline with logging

set -e  # Exit on error

mkdir -p logs
log_file="logs/run_all_$(date +%Y%m%d_%H%M%S).log"

echo "Running analysis pipeline..."
echo "Log file: $log_file"

Rscript run_all.R 2>&1 | tee "$log_file"

echo "Done. Log saved to $log_file"
