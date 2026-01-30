#!/bin/bash
# Download CES/CCES data files from Harvard Dataverse
# This script downloads the .dta (Stata) files for 2014-2024

set -e
cd "$(dirname "$0")/../data/raw"

BASE_URL="https://dataverse.harvard.edu/api"

# Function to get file ID for .dta file from a dataset
get_dta_file_id() {
    local doi="$1"
    curl -s -L "${BASE_URL}/datasets/:persistentId/?persistentId=${doi}" | \
        python -c "
import sys, json
d = json.load(sys.stdin)
for f in d['data']['latestVersion']['files']:
    df = f['dataFile']
    # Check both filename and originalFileName for .dta extension
    fname = df.get('filename', '')
    orig = df.get('originalFileName', '')
    if fname.endswith('.dta'):
        print(df['id'], fname)
        break
    elif orig.endswith('.dta'):
        print(df['id'], orig)
        break
"
}

# Function to download a file by ID in original format
download_file() {
    local file_id="$1"
    local filename="$2"
    echo "Downloading ${filename} (file ID: ${file_id})..."
    curl -L -o "${filename}" "${BASE_URL}/access/datafile/${file_id}?format=original"
    echo "Done: ${filename}"
}

echo "=== Downloading CES/CCES Common Content Data Files ==="
echo ""

# Dataset DOIs
declare -A DOIS=(
    ["2014"]="doi:10.7910/DVN/XFXJVY"
    ["2016"]="doi:10.7910/DVN/GDF6Z0"
    ["2018"]="doi:10.7910/DVN/ZSBZ7K"
    ["2020"]="doi:10.7910/DVN/E9N6PH"
    ["2022"]="doi:10.7910/DVN/PR4L8P"
    ["2024"]="doi:10.7910/DVN/X11EP6"
)

for year in 2014 2016 2018 2020 2022 2024; do
    doi="${DOIS[$year]}"
    echo ""
    echo "--- Processing ${year} (${doi}) ---"

    # Get file info
    result=$(get_dta_file_id "${doi}")
    file_id=$(echo "$result" | cut -d' ' -f1)
    filename=$(echo "$result" | cut -d' ' -f2-)

    if [ -n "$file_id" ] && [ -n "$filename" ]; then
        download_file "$file_id" "$filename"
    else
        echo "ERROR: Could not find .dta file for ${year}"
    fi
done

echo ""
echo "=== Download complete ==="
ls -lh *.dta 2>/dev/null || echo "No .dta files found"
