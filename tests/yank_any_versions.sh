#!/usr/bin/env bash
# Run the yank-any tests against several versions of bash at once, each in a
# container made from the official bash image.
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

work=$(mktemp -d)
mkdir -p "${work}/share/tests"
cp "${repo}/.bash_yank_any" "${repo}/.bash_profile" "${work}/share/"
cp "${repo}/tests/yank_any_test.py" "${work}/share/tests/"

for version in "${versions[@]}"; do
    "${runtime}" run --rm --cpus 1 --memory 512M --volume "${work}/share:/repo" "bash:${version}" sh -c '
        apk add --quiet --no-cache python3 >/dev/null &&
        YANK_ANY_BASH=/usr/local/bin/bash python3 -B /repo/tests/yank_any_test.py
    ' >"${work}/${version}.log" 2>&1 &
done
wait

failed=0
for version in "${versions[@]}"; do
    # unittest ends with "OK" or "FAILED (...)"; the test file adds a line
    # after it, and anything else means the tests did not run at all.
    result=$(grep -E '^(OK|FAILED)' "${work}/${version}.log" | tail -n 1)
    [[ ${result} == OK* ]] || failed=1
    printf 'bash %-4s %s\n' "${version}" "${result:-did not run}"
done
if ((failed)); then
    echo "logs: ${work}"
else
    rm -rf "${work}"
fi
exit "${failed}"
