#!/bin/bash
# Build the site, and package it as target/deploy/threshold-qc.tar.gz.
# The collector's output directory goes beside index.html, as `data`.

set -euo pipefail

cd "$(dirname "$0")/.."
npm run release

deploy_dir=target/deploy/threshold-qc
rm -rf "$deploy_dir"
mkdir -p "$deploy_dir/js"
cp -r resources/public/{css,images,favicon.ico,index.html} "$deploy_dir"
cp resources/public/js/main.js "$deploy_dir/js/"
tar -czf target/deploy/threshold-qc.tar.gz -C target/deploy threshold-qc
