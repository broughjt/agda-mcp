# agda-mcp

This tool lets coding agents call the same interactive commands that humans use to develop Agda programs. This includes things like loading and type-checking a file, checking or inferring the type of an expression, showing the expected type for a hole along with its local context, replacing a hole with an expression, case splitting on a variable, etc.

There are two frontends. Agents can either call interactive commands through an `agdai` CLI or as tools in the harness through a Model Context Protocol (MCP) server. Both frontends give access to the same set of interactive commands. The commands are only implemented once and are shared by both frontends through a library.

I am sort of partial to the `agdai` command line interface because it participates in the Unix philosophy. With the MCP interface, the response text ends up in the agents context window, and it has to directly produce more text itself to act on the resulting information. With the CLI however, an agent can write a more complicated shell command to pass the results of an `agdai` subcommmand through to other programs. For example, (TODO cool example).

Right now, the supported interactive commands are `load`, `give`/`refine`, `infer`, `check`, and `case-split`. I plan to add more as I get time, prioritized roughly on the commands I find the most useful. If a command you want is missing, feel free to submit an issue or make a PR.

Also, I have targeted Agda 2.9.0 because it was released towards the end of my work towards v0.1. If you need Agda 2.8.0, I could probably be convinced to hack together the necessary CPP macros.

# TODO: Installation

TODO: Either through Nix or build from source

# TODO: Setup

TODO: Claude Code, Codex, Pi Coding Agent, and OpenCode

# TODO: Comparison to other tools (maybe?)
