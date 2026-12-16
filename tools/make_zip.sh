#!/usr/bin/env bash
# Rebuild ml-statistical-horizons-3day-materials.zip at the top of the repository.
# Run this from anywhere; it finds the repository root from this script's location.
set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
zip_name="ml-statistical-horizons-3day-materials.zip"
stage_dir="$(mktemp -d)/ml-statistical-horizons-3day"

mkdir -p "$stage_dir"
cp -R "$repo_root/slides" "$stage_dir/slides"
cp -R "$repo_root/tutorials" "$stage_dir/tutorials"

cat > "$stage_dir/README.txt" <<'EOF'
Machine Learning: Statistical Horizons seminar materials (3-day, January 2027)

Setup, once:
1. Install R: https://cran.r-project.org/
2. Install RStudio: https://posit.co/download/rstudio-desktop/
3. Open this folder in RStudio, open tutorials/packages_needed.R, and run the
   whole script. It installs every package the tutorials use and loads them,
   so any problem shows up now instead of partway through a tutorial.

Each day's slides are in slides/ as a PDF. Each day's tutorials are in
tutorials/day1_intro_and_evaluation, tutorials/day2_regression_and_regularization,
and tutorials/day3_learners_and_interpretation. Open a tutorial's .R file in
RStudio and run it line by line or chunk by chunk; the comments explain each
step. Every tutorial's data/ folder travels with it, and each script's data-read
line has a commented-out local alternative right below it for working offline.
EOF

cd "$(dirname "$stage_dir")"
rm -f "$repo_root/$zip_name"
zip -r -q "$repo_root/$zip_name" "$(basename "$stage_dir")"
rm -rf "$(dirname "$stage_dir")"

echo "Wrote $repo_root/$zip_name"
