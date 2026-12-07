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
    echo "Localisation check failed! Running interactive fix script ..."
	./scripts/yavsrg.sh locale_fix
    echo "Done! Run the script again to re-check"
	divider
    exit 1
else
	echo "Localisation files are correct!"
fi
divider

# Formatting
echo "Running: Automatic formatting"
if output="$(git status --porcelain 2>&1)"; then
    status=0
else
    status=$?
fi

if [[ "$status" -ne 0 || -n "$output" ]]; then
    if [[ -n "$output" ]]; then
        printf 'Uncommited changes:\n%s\n' "$output"
    fi
    echo "Commit all your changes first, then the auto-formatter can run."
	divider
    exit 1
fi

./scripts/yavsrg.sh format && git commit -a -m "chore: automatic formatting" || true
divider

echo ""
echo "All checks passed, code was auto-formatted! You're ready to open a PR"
exit 0