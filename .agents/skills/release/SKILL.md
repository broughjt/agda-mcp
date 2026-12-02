---
name: release
description: Cut a release of agda-mcp. Proposes the version, drafts missing changelog entries, makes the release commit and tag, and, once the user confirms, pushes them and creates the GitHub release. Use when the user asks to release or publish a new version.
---

# Cut a release

The user writes the release notes and decides when the release becomes public. You do the rest. There are two places to stop and wait: step 2, while the user edits the changelog if you drafted anything, and step 5, before anything is pushed. Asking for a release is not the confirmation step 5 needs.

## 1. Check the starting point

Run `git fetch --tags origin`. Releases are cut from `main`, with a clean working tree, nothing on `origin/main` that is missing locally, and no `fixup!`, `squash!` or `amend!` commits in `git log --oneline origin/main..main`. If the work to release is on another branch, or any of this does not hold, say so and ask. Do not merge, stash or rebase on your own.

Find the last release with `git describe --tags --abbrev=0 --match 'v*'`.

## 2. Settle the changelog and the version

Read the commits and the diff from the last tag to `HEAD`. Look for changes users can see, above all to the interface that the version numbers cover: the `agdai` subcommands and their arguments, the `--json` output, the exit codes, and the names and inputs of the MCP tools. Judge by the diff and not by the commit subjects, since a breaking change is often a side effect of an addition. `app/agdai/Main.hs` has the subcommands and their arguments, `protocol-tools/` the JSON output and the MCP inputs, and `app/agda-mcp/Main.hs` the MCP tools.

Compare what you find with the entries under `## Unreleased` in `CHANGELOG.md`, and draft any that are missing. Write each entry for someone who uses the tools, with the old and new forms for a breaking change. Use the present tense and say what is new, as Agda's changelog does: "New `compute` command, which…", "`infer` now works…". Use the past tense for removals: "Dropped support for…". Do not reword entries that are already there. If one is wrong, tell the user.

Choose the version. A change that breaks that interface increases the second number (0.1 to 0.2), and any other change increases the third. The tag and the changelog have three numbers (`v0.2.0`, `0.2.0`), and the cabal file has a fourth, always 0 (`0.2.0.0`).

Tell the user the version you propose and the change that decides it, and which entries you drafted. If you drafted any or found one that is wrong, wait while they edit `CHANGELOG.md`, then read the file again and leave their wording alone. Otherwise go on.

## 3. Make the release commit

- `CHANGELOG.md`: rename `## Unreleased` to `## X.Y.Z (YYYY-MM-DD)`, with today's date.
- `agda-mcp.cabal`: set `version`. The MCP server reads its version from here.
- `README.md`: set the tag in the `git clone --branch` command.

Search the tracked files for the old version in case it has been written anywhere else. Earlier changelog entries keep theirs.

Then run the checks, all of which must pass:

```sh
nix develop -c cabal check
nix develop -c cabal build --enable-tests all
nix develop -c cabal test --enable-tests
nix develop -c fourmolu --mode check test app interaction model protocol protocol-client protocol-server protocol-tools tools
nix flake check
```

If one fails, stop and report it. A fix is its own commit, made before the release commit.

Commit with the subject `Release vX.Y.Z`.

## 4. Tag it

```sh
git tag -a vX.Y.Z -m vX.Y.Z
```

The user's Git configuration may sign the tag. If signing fails, ask the user to run the command, and do not turn signing off.

## 5. Stop for confirmation

Show the user:

- the release commit's diff
- the commits that will be pushed (`git log --oneline origin/main..main`) and the tag
- the release notes, which are the version's section of `CHANGELOG.md` without its heading

Ask whether to publish, and wait. If they want changes, amend the release commit, delete the local tag and make it again, rerun the checks if anything but prose changed, and ask again.

## 6. Publish

Write the release notes to a temporary file, copied exactly, and then:

```sh
git push --atomic origin main vX.Y.Z
gh release create vX.Y.Z --verify-tag --title vX.Y.Z --notes-file <file>
```

If the push is rejected, stop and report it. Never force it.

## 7. Check the result

```sh
gh release view vX.Y.Z
nix run github:broughjt/agda-mcp/vX.Y.Z#agdai -- --help
```

Give the user the release's URL.

Never move or delete a tag that has been pushed, since people may already have fetched it. A mistake in a published release is fixed by the next one.
