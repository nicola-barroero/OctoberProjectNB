#!/usr/bin/env bash
set -euo pipefail


DATA_DIR=${DATA_DIR:-/data}
OUT_DIR=${OUT_DIR:-/out}


echo "📂 Using data directory: ${DATA_DIR}"
echo "📁 Using output directory: ${OUT_DIR}"


R -q -e "OctoberProjectNB::run_pipeline(data_dir='${DATA_DIR}', out_dir='${OUT_DIR}')"