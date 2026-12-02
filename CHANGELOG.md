# Changelog

## 0.2.0 (2026-12-02)

### Breaking

- The `agdai infer` command now takes its goal as a flag instead of a positional argument, so `agdai infer LOAD_ID GOAL EXPRESSION` is now written `agdai infer LOAD_ID EXPRESSION --goal GOAL`.

### Added

- New `compute` command, which computes the normal form of an expression, either at a specified goal or at the top level of the file.
- The `infer` command now works at the top level of the file when no goal is specified.
- New `--version` flag for `agdai`, `agdai-daemon`, and `agda-mcp`.
- The `agdai status` command now reports the Agda version of the daemon.

## 0.1.0 (2026-12-02)

First release, which includes the `agdai` CLI and the `agda-mcp` MCP server. Supported tools are `load`, `goal`, `give` (with refine), `check`, `infer`, and `case-split`. Supports both Agda 2.8 and Agda 2.9.
