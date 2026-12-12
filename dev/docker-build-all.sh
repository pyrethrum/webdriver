#!/bin/bash

# Exit immediately if a command exits with a non-zero status
set -e

# Resolve the directory containing this script. The individual
# docker-build-*.sh scripts expect to be run from the dev/ directory.
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$SCRIPT_DIR"

# Build containers in dependency order:
#   haskell -> webdriver-precore -> webdriver-precore-firefox -> ci-test
bash docker-build-haskell.sh
bash docker-build-webdriver-precore.sh
bash docker-build-webdriver-precore-firefox.sh
bash docker-build-ci-test.sh

echo "All Docker images built successfully."
