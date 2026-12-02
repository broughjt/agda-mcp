# agda-mcp

This tool lets coding agents call the same interactive commands that humans use to develop Agda programs. Those commands include things like loading and type-checking a file, checking or inferring the type of an expression, showing the expected type for a hole along with its local context, replacing a hole with an expression, case splitting on a variable.

There are two frontends. You can use the `agdai` CLI or the `agda-mcp` Model Context Protocol (MCP) server. Both frontends support the same set of interactive commands, and those commands are implemented once and then shared by both frontends through a library.

I am sort of partial to the `agdai` command line interface, but I have kept the MCP interface in case other people have different preferences, and for the MCP brand recognition.

I prefer the CLI because it participates in the Unix philosophy. The CLI outputs plain text or JSON on stdout, which can then be consumed by other programs. In most coding agent harnesses (Pi codemode is an exception to this), MCP tool call output goes directly into the model's context window. If an agent only wants one field out of a big response, it can't filter the response beforehand. Similarly, if it wants to make multiple attempts, each of those has to end up in the context window before it can be acted upon. In contrast, with the CLI, an agent can call `agdai` as part of a larger shell script that does the filtering or looping, and it only has to read the end result.

Here are two tidied-up examples of commands I've actually observed agents write. This command lists files in a project by their number of open goals:

```sh
fd -e agda | xargs -n1 agdai --json load | jq -r '"\(.goals | length)\t\(.path)"' | sort -rn
```

```
2	/home/you/project/src/Example.agda
1	/home/you/project/src/Other.agda
0	/home/you/project/src/Done.agda
```

This one checks a candidate expression against each hole in file to find out, without writing anything, which ones would be accepted:

```sh
id=$(agdai --json load src/Example.agda | jq -r .load_id)
for spec in '0|refl' '1|cong suc (double-+ n)'; do
  goal=${spec%%|*}; expression=${spec#*|}
  agdai --json check "$id" "$goal" "$expression" | jq -c '{goal, kind}'
done
```

```
{"goal":0,"kind":"ok"}
{"goal":1,"kind":"error"}
```

Right now, the supported interactive commands are `load`, `goal`, `give` (and refine), `infer`, `compute`, `check`, and `case-split`. I plan to add more as I get time, prioritized roughly by which ones I would find most useful. In the meantime, if a command you want is missing, feel free to submit an issue or make a PR.

There is support for both Agda 2.8 and Agda 2.9. Agda 2.9.0 was released towards the end of my work on v0.1, but I anticipate it might take a while for everyone to switch over (for example, nixpkgs hasn't added Agda 2.9 yet).

## Installation

There are two frontends, and so there are two different packages. You only need to install the frontend of your choice.

One thing to know is that we call Agda as a Haskell library instead of talking to it over stdin/stdout, so you'll want to match the Agda version you're using. Nothing will break if you install a different version than the Agda you already have, since Agda keeps its interface files in a `_build/<version>` directory, so they won't clash, but you'll be type-checking once for each version, which is wasteful and potentially confusing.

### Without Nix

You will need GHC 9.12 and `cabal`. Clone the repository:

```sh
git clone --branch v0.2.0 https://github.com/broughjt/agda-mcp
cd agda-mcp
cabal update
```

By default `cabal` will pick the newest Agda version allowed by the package constraints, which is 2.9.0 right now. So if you want to use Agda 2.9, do:

```sh
cabal install all:exes
```

Otherwise, if you want Agda 2.8, do:

```sh
cabal install --constraint='Agda == 2.8.*' all:exes
```

This will install `agdai`, `agdai-daemon`, and `agda-mcp` to `~/.local/bin`. Probably you should add that directory to your `PATH`, because `agdai` looks on `PATH` to find `agdai-daemon`.

TODO: Upload to Hackage so people can do `cabal install agda-mcp` without cloning the repository (requires upload privileges I don't have right now).

### With Nix

Try it without installing:

```sh
nix run github:broughjt/agda-mcp#agdai -- --help
```

The flake includes packages for `agdai` and `agda-mcp`, and it includes versions of those for both Agda 2.9 and Agda 2.8. There is an overlay to add `agdai` and `agda-mcp` to the package set. There is also an overlay for Agda 2.9, since it isn't in nixpkgs yet.

Flake setup:

```nix
inputs.agda-mcp.url = "github:broughjt/agda-mcp";
# Optional. The overlay builds against your nixpkgs either way.
inputs.agda-mcp.inputs.nixpkgs.follows = "nixpkgs";

# ...

let
  pkgs = import nixpkgs {
    inherit system;
    overlays = [ agda-mcp.overlays.default ];
  };
  libraries = p: [ p.standard-library ];
in
pkgs.mkShell {
  packages = [
    (pkgs.agda.withPackages libraries)
    # Whichever frontend you use:
    (pkgs.agdai.withPackages libraries)
    (pkgs.agda-mcp.withPackages libraries)
  ];
}
```

If you want Agda 2.9 instead of Agda 2.8, add the overlay for it:

```nix
overlays = [
  agda-mcp.overlays.agda_2_9
  agda-mcp.overlays.default
];
```

Note: you will need a relatively recent nixpkgs because the Haskell `mcp-server` package I'm using had a recent release.

## Setup

### `agdai`

With `agdai` you don't really need to configure anything. Once you've installed it, agents can just call it with their shell tool. The intention is that agents will be able to figure out how to use it by reading the `--help` text. However, they probably need to be told that it exists, so consider adding instructions to you prompt or `AGENTS.md` file to use `agdai` to develop Agda proofs interactively and to start by reading `agdai --help`.

Side note: if you use `agdai`, it is probably a good idea to have `jq` installed so your agent can use it to munge JSON output of the `--json` flag.

### `agda-mcp`

The `agda-mcp` executable is a stdio MCP server.

Here are the relevant setup commands for a few different coding agent harnesses:

Claude Code:

```sh
claude mcp add agda-mcp -- agda-mcp
```

Codex:

```sh
codex mcp add agda-mcp -- agda-mcp
```

Pi:

```sh
pi mcp add agda-mcp --exposure direct -- agda-mcp
```

OpenCode:

```sh
opencode mcp add agda-mcp -- agda-mcp
```

If you are using a coding agent harness not listed here, the agent can probably help you get set up. If you are using Nix and added `agda-mcp` to the dev shell, you might consider setting the command to `nix develop --command agda-mcp` so the agent harness does not have to be launched from inside the dev shell.
