# Changelog

## Unreleased

### Breaking

- `agdai infer` takes its goal as a flag instead of a positional argument, so `agdai infer LOAD_ID GOAL EXPRESSION` is now `agdai infer LOAD_ID EXPRESSION --goal GOAL`.

### Added

- `compute` computes the normal form of an expression, either at a specified goal or at the top level of the file.
- `infer` works at the top level of the file when no goal is given.
- `agdai`, `agdai-daemon`, and `agda-mcp` have a `--version` flag. For `agdai-daemon` and `agda-mcp`, it includes the Agda version they were built with.
- `agdai status` reports the Agda version of the running daemon, as `agda_version` in the `--json` output.

## 0.1.0 (2026-12-02)

First release, which includes the `agdai` CLI and the `agda-mcp` MCP server. Supported tools are `load`, `goal`, `give` (with refine), `check`, `infer`, and `case-split`. Supports both Agda 2.8 and Agda 2.9.
