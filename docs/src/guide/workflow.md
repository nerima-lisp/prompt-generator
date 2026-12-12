# Workflow

A prompt repository commits both its sources and the generated Markdown. Agents and
configuration read the Markdown directly, so nothing has to build at evaluation time, and a
review shows both the source change and its effect on the output.

## Layout

```text
src/                     sources, one per generated file
src/project.lisp         description budget and facts
skills/ commands/ ...    generated Markdown
facts.json               generated facts
flake.nix                pins prompt-generator and runs the check
```

## Pinning the generator

Add the generator as a flake input and expose it, so every contributor runs the same version.
The `follows` line assumes the flake also has a `nixpkgs` input:

```nix
inputs.prompt-generator = {
  url = "github:nerima-lisp/prompt-generator";
  inputs.nixpkgs.follows = "nixpkgs";
};
```

Inside `outputs = { self, nixpkgs, prompt-generator }: ...`, for each `system` with
`pkgs = nixpkgs.legacyPackages.${system}`, the app runs the generator and the check compares the
committed Markdown with what the sources generate:

```nix
apps.${system}.default = {
  type = "app";
  program = nixpkgs.lib.getExe prompt-generator.packages.${system}.default;
};
checks.${system}.generated = pkgs.runCommand "prompts-generated" { } ''
  ${nixpkgs.lib.getExe prompt-generator.packages.${system}.default} check ${./src} ${./.}
  touch $out
'';
```

## Each change

1. Edit a file under `src/`.
2. Run `nix run . -- generate src .` to rewrite the Markdown.
3. Run `nix flake check`; it fails when the Markdown is stale or a check fails. In a Git
   repository a flake sees only tracked files, so add new sources and Markdown to the index
   first, or run `nix flake check path:.` to check the working tree as it is.
4. Commit the source and the Markdown together.

Editing generated Markdown by hand fails the check on the next run, so the source stays the only
place a change is made.
