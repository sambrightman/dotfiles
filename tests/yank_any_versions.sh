#!/usr/bin/env bash
# Run the yank-any tests against several versions of bash, each in a container
# made from the official bash image.
#
#   tests/yank_any_versions.sh [version...]
#
# Needs Apple's container, docker or podman; CONTAINER_RUNTIME chooses one.
# Only a copy of the files the tests read is shared with the containers.
set -u

repo=$(cd "$(dirname "$0")/.." && pwd)
versions=("$@")
((${#versions[@]})) || versions=(3.2 4.0 4.1 4.2 4.3 4.4 5.0 5.1 5.2 5.3)
runtime=${CONTAINER_RUNTIME:-$(command -v container || command -v docker || command -v podman)}
[[ -n ${runtime} ]] || { echo "no container runtime found" >&2; exit 1; }

share=$(mktemp -d)
trap 'rm -rf "${share}"' EXIT
mkdir "${share}/tests"
cp "${repo}/.bash_yank_any" "${repo}/.bash_profile" "${share}/"
cp "${repo}/tests/yank_any_test.py" "${share}/tests/"

failed=0
for version in "${versions[@]}"; do
    echo "== bash ${version}"
    "${runtime}" run --rm --volume "${share}:/repo" "bash:${version}" sh -c '
        apk add --quiet --no-cache python3 >/dev/null &&
        YANK_ANY_BASH=/usr/local/bin/bash python3 -B /repo/tests/yank_any_test.py
    ' || failed=1
done
exit "${failed}"
