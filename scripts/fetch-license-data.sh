#!/usr/bin/env bash
# fetch SPDX license-list-data and install the pieces this project needs:
#   data/template/*.template.txt   (embedded into the binary at compile time)
#   data/header/*.template.txt     (standard license headers, from json/details)
#   data/licenses.json, data/exceptions.json
#   test/fixtures/text/*.txt       (reference license texts, used by the self-test)
#
# usage: scripts/fetch-license-data.sh [TAG]   (default: latest release)
set -euo pipefail
cd "$(dirname "$0")/.."

tag="${1:-}"
if [[ -z "$tag" ]]; then
  tag=$(curl -fsSL https://api.github.com/repos/spdx/license-list-data/releases/latest \
        | sed -n 's/.*"tag_name": *"\([^"]*\)".*/\1/p' | head -1)
fi
echo "Fetching spdx/license-list-data $tag"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
curl -fsSL "https://github.com/spdx/license-list-data/archive/refs/tags/${tag}.tar.gz" \
  | tar xz -C "$work"
src=$(echo "$work"/*/)

rm -rf data/template data/header test/fixtures/text
mkdir -p data/header test/fixtures
cp -r "$src/template" data/template
# license-list-data only has the header templates inside each license's json
python3 -I - "$src/json/details" data/header <<'PY'
import json, os, sys
details, out = sys.argv[1], sys.argv[2]
for name in sorted(os.listdir(details)):
    with open(os.path.join(details, name), encoding="utf-8") as f:
        d = json.load(f)
    header = (d.get("standardLicenseHeaderTemplate") or "").strip()
    if not header:
        continue
    prefix = "deprecated_" if d.get("isDeprecatedLicenseId") else ""
    with open(os.path.join(out, prefix + d["licenseId"] + ".template.txt"), "w", encoding="utf-8") as f:
        f.write(header + "\n")
PY
cp "$src/json/licenses.json" "$src/json/exceptions.json" data/
cp -r "$src/text" test/fixtures/text
echo "$tag" > data/VERSION
echo "Installed $(ls data/template | wc -l) templates and $(ls data/header | wc -l) headers for license list $tag"
