# Container Files

This document describes the Docker container hierarchy and their associated build/push scripts.

## Dependency Diagram

```
ubuntu:25.04
    └── dockerfile-haskell (ghcr.io/pyrethrum/haskell)
            └── dockerfile-webdriver-precore (ghcr.io/pyrethrum/webdriver-precore)
                    └── dockerfile-webdriver-precore-firefox (ghcr.io/pyrethrum/webdriver-precore-firefox)
                            ├── dockerfile-ci-test (ghcr.io/pyrethrum/ci-test)
                            └── devcontainer.json (dev container)
```

## Container Files Table

| File Name | Tag Name | Depends On | Description |
|-----------|----------|------------|-------------|
| [dockerfile-haskell](dockerfile-haskell) | ghcr.io/pyrethrum/haskell:latest | [ubuntu:25.04](https://hub.docker.com/_/ubuntu) | Base Haskell development image with GHCup, GHC, and essential build tools |
| [dockerfile-webdriver-precore](dockerfile-webdriver-precore) | ghcr.io/pyrethrum/webdriver-precore:latest | [dockerfile-haskell](dockerfile-haskell) | Copies repo source (context: repo root) and pre-builds dependencies with cabal |
| [dockerfile-webdriver-precore-firefox](dockerfile-webdriver-precore-firefox) | ghcr.io/pyrethrum/webdriver-precore-firefox:latest | [dockerfile-webdriver-precore](dockerfile-webdriver-precore) | Adds Firefox and geckodriver for browser automation testing |
| [dockerfile-ci-test](dockerfile-ci-test) | ghcr.io/pyrethrum/ci-test:latest | [dockerfile-webdriver-precore-firefox](dockerfile-webdriver-precore-firefox) | CI container that copies local source files and configures test environment |
| [devcontainer.json](../.devcontainer/devcontainer.json) | None | [dockerfile-webdriver-precore-firefox](dockerfile-webdriver-precore-firefox) | VS Code dev container |

# Build & Push Scripts

### all

Build (all containers in dependency order):
```bash
bash docker-build-all.sh
```

Push (all containers; prompts for credentials once):
```bash
bash docker-push-all.sh
```

### dockerfile-haskell

Build:
```bash
bash docker-build-haskell.sh
```

Push:
```bash
bash docker-push-haskell.sh
```

### dockerfile-webdriver-precore

Build:
```bash
bash docker-build-webdriver-precore.sh
```

Push:
```bash
bash docker-push-webdriver-precore.sh
```

### dockerfile-webdriver-precore-firefox

Build:
```bash
bash docker-build-webdriver-precore-firefox.sh
```

Push:
```bash
bash docker-push-webdriver-precore-firefox.sh
```

### dockerfile-ci-test

Build:
```bash
bash docker-build-ci-test.sh
```

Push:
```bash
bash docker-push-ci-test.sh
```

# Hackage Upload

Both scripts run from the `webdriver-precore` package directory and prompt for your Hackage API key if it is not passed as the first argument.

**Don't forget to update the [Change Log](../webdriver-precore/ChangeLog.md) and test [Tests Change Log](../webdriver-precore/test/ChangeLog.md)**

### Candidate

Uploads the source tarball and generated docs to the Hackage **candidate** area for review:

```bash
cd webdriver-precore
```

```bash
bash ../dev/upload-package.sh
```

Or pass the API key directly instead of being prompted:

```bash
bash ../dev/upload-package.sh <API_KEY>
```

### Release

Publishes the package (source tarball and docs) directly to Hackage:

```bash
cd webdriver-precore
```

```bash
bash ../dev/release-package-upload.sh
```

Or pass the API key directly instead of being prompted:

```bash
bash ../dev/release-package-upload.sh <API_KEY>
```
# GitHub Release

Create a GitHub Release for each version published to Hackage.

1. Tag the release commit, following the existing `release-<version>` convention:

```bash
git tag -a release-<version> -m "webdriver-precore <version>"
git push origin release-<version>
```

2. Create the release and attach the Hackage source tarball. Using the GitHub CLI:

```bash
gh release create release-<version> \
  --title "webdriver-precore <version>" \
  --notes "See the ChangeLog for details" \
  dist-newstyle/sdist/webdriver-precore-<version>.tar.gz
```

Alternatively, create the release in the browser at https://github.com/pyrethrum/webdriver/releases/new and upload the source tarball there.
