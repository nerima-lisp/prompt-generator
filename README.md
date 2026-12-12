# prompt-generator

[![CI](https://github.com/nerima-lisp/prompt-generator/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/nerima-lisp/prompt-generator/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)
[![Documentation](https://img.shields.io/badge/docs-MkDocs%20Material-0a7a5a)](https://nerima-lisp.github.io/prompt-generator/)

`prompt-generator` writes the Markdown that coding agents load (instructions, Agent Skills,
slash commands, subagents, and output styles) from sources written as Lisp data. Before it
writes anything, it checks that every cross-reference names an existing section, that each
document carries the frontmatter its loader needs, that values shared with configuration are
defined once, and that size budgets hold. Permissions marked as rules are checked for
contradictions across documents: two rules that give different verdicts in the same situation
stop the build. It targets SBCL and has no runtime dependencies.

Full documentation is published at <https://nerima-lisp.github.io/prompt-generator/>.
The source for that site lives in [docs/src/](docs/src/).

## Quick Start

`src/skills/greeting/SKILL.lisp`:

```lisp
(skill "greeting"
  :description "Use when greeting the user."
  "Greet the user by name."
  (section "Tone"
    "Keep it short. See " (ref :skill "greeting" "Tone") "."))
```

```sh
nix run github:nerima-lisp/prompt-generator -- generate src .   # writes skills/greeting/SKILL.md
nix run github:nerima-lisp/prompt-generator -- check src .      # exits 1 if the Markdown is stale
```

## Install

In a flake that has a `nixpkgs` input:

```nix
# flake.nix
inputs.prompt-generator = {
  url = "github:nerima-lisp/prompt-generator";
  inputs.nixpkgs.follows = "nixpkgs";
};
```

The package is `prompt-generator.packages.${system}.default`, for `x86_64-linux` and
`aarch64-darwin`.

## Documentation

- [Getting started](https://nerima-lisp.github.io/prompt-generator/getting-started/)
- [Source format](https://nerima-lisp.github.io/prompt-generator/guide/source-format/)
- [Checks](https://nerima-lisp.github.io/prompt-generator/reference/checks/)
- [Workflow](https://nerima-lisp.github.io/prompt-generator/guide/workflow/)

## Development

```sh
nix develop          # SBCL with CL_SOURCE_REGISTRY already set
nix run .#test       # run the test suite
nix flake check      # tests + executable + formatting + docs, the same gate CI uses
nix fmt              # format Nix sources (treefmt)
```

Tests live in `t/` and run under [cl-weave](https://github.com/nerima-lisp/cl-weave),
the org's test framework.

## Contributing

See the org-wide [CONTRIBUTING](https://github.com/nerima-lisp/.github/blob/main/CONTRIBUTING.md)
guide and the [package standard](https://github.com/nerima-lisp/.github/blob/main/PACKAGE_STANDARD.md).

## Support

See [SUPPORT](https://github.com/nerima-lisp/.github/blob/main/SUPPORT.md).

## License

MIT. See [LICENSE](LICENSE).
