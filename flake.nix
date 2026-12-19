{
  description = "Generate coding-agent prompt Markdown from checked Lisp sources.";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    cl-nix-forge = {
      url = "github:nerima-lisp/cl-nix-forge/v0.8.0";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
      inputs.orgsite.follows = "orgsite";
    };

    orgsite = {
      url = "github:nerima-lisp/orgsite/v0.1.0";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    cl-weave = {
      url = "github:nerima-lisp/cl-weave/v1.7.0";
      flake = false;
    };

    cl-text-similarity-kit = {
      url = "github:nerima-lisp/cl-text-similarity-kit/d4d44fc3e1cea990e519a7fa3ccfeea789662918";
      flake = false;
    };

    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      cl-nix-forge,
      orgsite,
      cl-weave,
      cl-text-similarity-kit,
      treefmt-nix,
    }:
    let
      # aarch64-darwin is declared, against the org's Linux-only default, because the prompt
      # repositories that run this generator are edited on macOS.
      systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];
    in
    cl-nix-forge.lib.${builtins.head systems}.mkPackageFlake {
      inherit self systems nixpkgs;
      pname = "prompt-generator";
      asd = ./prompt-generator.asd;
      root = ./.;
      meta = {
        description = "Generate coding-agent prompt Markdown from checked Lisp sources.";
        homepage = "https://github.com/nerima-lisp/prompt-generator";
        license = nixpkgs.lib.licenses.mit;
        platforms = nixpkgs.lib.platforms.unix;
        mainProgram = "prompt-generator";
      };
      # ASDF resolves :build-pathname against the system's :pathname "src".
      executable.programPath = "src/prompt-generator";
      # The tests check that this guide lists every frontmatter field the reader accepts.
      sourceInclude = [ ./docs/src/guide/claude-code.org ];
      lispDependencies = ctx: [
        (ctx.cl.lispDerivation {
          pname = "cl-text-similarity-kit";
          version = ctx.cl.fromAsdSystem (cl-text-similarity-kit + "/cl-text-similarity-kit.asd");
          src = cl-text-similarity-kit;
          lispSystem = "cl-text-similarity-kit";
        })
      ];
      lispCheckDependencies = ctx: [
        (ctx.cl.lispDerivation {
          pname = "cl-weave";
          version = ctx.cl.fromAsdSystem "${cl-weave}/cl-weave.asd";
          src = cl-weave;
          lispSystem = "cl-weave";
        })
      ];
      extraOutputs = ctx: {
        checks.executable = ctx.executable;
      };
      docs.root = ./docs;
      docs.orgsite = orgsite;
      treefmt.evalModule = treefmt-nix.lib.evalModule;
    };
}
