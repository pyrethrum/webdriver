#!/bin/bash

# Exit immediately if a command exits with a non-zero status
set -e

# Resolve the directory containing this script so the individual
# docker-push-*.sh scripts can be found regardless of where this is run from.
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$SCRIPT_DIR"

# Ask for credentials once, then export them so each individual
# docker-push-*.sh script does not prompt again.
if [ -z "$USERNAME" ] || [ -z "$AUTH_TOKEN" ]; then
  if [ "$#" -eq 2 ]; then
    USERNAME="$1"
    AUTH_TOKEN="$2"
  else
    echo "This script uploads all images to GitHub Container Registry."
    echo "It requires your GitHub username and API key (asked once)."
    read -p "Enter your GitHub username: " USERNAME
    read -sp "Enter your GITHUB Auth Token: " AUTH_TOKEN
    echo
  fi
fi

export USERNAME
export AUTH_TOKEN

# Push containers in dependency order:
#   haskell -> webdriver-precore -> webdriver-precore-firefox -> ci-test
bash docker-push-haskell.sh
bash docker-push-webdriver-precore.sh
bash docker-push-webdriver-precore-firefox.sh
bash docker-push-ci-test.sh

echo "All Docker images pushed successfully."
