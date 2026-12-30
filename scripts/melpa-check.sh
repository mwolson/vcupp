#!/usr/bin/env bash

set -euo pipefail

# shellcheck source=scripts/include.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" &>/dev/null && pwd)"/include.sh

TOPDIR="$(get_topdir)"

"${TOPDIR}"/scripts/byte-compile.sh --check
for file in vcupp.el vcupp-batch.el vcupp-native-comp.el vcupp-install-packages.el; do
    "${TOPDIR}"/scripts/checkdoc.sh "${file}"
done
"${TOPDIR}"/scripts/package-lint.sh
"${TOPDIR}"/scripts/melpa-build-install-check.sh
