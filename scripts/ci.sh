#!/usr/bin/env bash

set -euo pipefail

SCRIPT_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(dirname "$SCRIPT_DIR")"
cd "$REPO_ROOT"

chmod +x ./scripts/yavsrg.sh

divider() { 
	echo "================================================" 
}

# Build and test
divider
echo "Running: dotnet build / dotnet test"
divider
if ! (dotnet build && dotnet test --no-build); then
	echo "Everything must build, all tests must pass!"
	divider
	exit 1
fi
divider

# Localisation
echo "Running: Localisation check"
if output="$(./scripts/yavsrg.sh locale_check 2>&1)"; then
    status=0
else
    status=$?
fi

if [[ "$status" -ne 0 || -n "$output" ]]; then
    if [[ -n "$output" ]]; then
		divider
        printf '%s\n' "$output"
    fi
    echo "Localisation check failed! Fix this by running './scripts/yavsrg.sh locale_fix' OR './scripts/pr.sh'"
	divider
    exit 1
else
	echo "Localisation files are correct!"
fi
divider

# Formatting
echo "Running: Code formatting check"
dotnet tool restore
if output="$(dotnet fantomas --check . 2>&1)"; then
    status=0
else
    status=$?
fi

if [[ "$status" -ne 0 || -n "$output" ]]; then
    if [[ -n "$output" ]]; then
		divider
        printf '%s\n' "$output"
    fi
    echo "Formatting check failed! Fix this by running './scripts/yavsrg.sh format' OR './scripts/pr.sh'"
	divider
    exit 1
else
	echo "Code formatting check passed!"
fi
divider

echo "All checks passed!"
exit 0