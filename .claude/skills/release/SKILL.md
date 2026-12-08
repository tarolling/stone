---
name: release
description: Checklist for releasing stone (a v<version> tag) or the VS Code extension and stone-lsp (a vscode-v<version> tag), covering changelogs, version bumps, tags, and the release workflows. Use when asked to cut, prepare, or check a release.
---

# Release stone or the VS Code extension

Background: `docs/internals/releasing.md`. Versions are bumped right after a release, so the recorded version is the next one to release, and its changes are listed under `## [Unreleased]` as they land: `CHANGELOG.md` for stone, `editors/vscode/CHANGELOG.md` for the extension and `stone-lsp`.

## stone

1. Make sure `main` is green in CI and `[Unreleased]` in `CHANGELOG.md` describes everything since the last release.
2. Check the notes the workflow will publish: `sh scripts/changelog.sh release-notes CHANGELOG.md <version>`.
3. Tag the commit whose `Cargo.toml` `version` is the one to release: `git tag v<version>` and push the tag. A `v[0-9]*` tag that matches `Cargo.toml` runs `.github/workflows/release.yml`, which builds `stone-<machine>.tar.gz` (and the Windows `.zip`) with `.sha256` files and publishes them as the Latest GitHub release that `install.sh`, `install.ps1`, and `stone update` read.
4. Right after, bump to the next version: `sh scripts/bump-version.sh stone <major|minor|patch|X.Y.Z>`. Since the current version is tagged, it also dates `[Unreleased]` as that version (`scripts/changelog.sh release`) and starts a new empty `[Unreleased]`. It prints the commands that commit the bump now and tag the next release later; run the commit after review.

## The VS Code extension and stone-lsp

1. Check `[Unreleased]` in `editors/vscode/CHANGELOG.md` and the version in `editors/vscode/package.json`.
2. Tag `vscode-v<version>` matching `package.json` and push it. `.github/workflows/vscode.yml` packages a `.vsix` per platform with `stone-lsp` bundled plus a universal one, publishes them to the VS Code Marketplace and Open VSX, and makes a GitHub release with `--latest=false`, so stone's own Latest release is untouched.
3. Bump afterward with `sh scripts/bump-version.sh vscode <major|minor|patch|X.Y.Z>`, which sets the extension and `stone-lsp` to one version.

## If the scripts change

Run `sh scripts/test-bump-version.sh`, `sh scripts/test-changelog.sh`, `sh scripts/test-install.sh` (after `cargo build`), and `shellcheck scripts/*.sh`; on Windows, `scripts/test-install.ps1` under both PowerShells.
