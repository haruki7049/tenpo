{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    haskell-flake.url = "github:srid/haskell-flake";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Haskell inputs
    aztecs.url = "github:haruki7049/aztecs";
    aztecs.flake = false;
    aztecs-gl.url = "github:haruki7049/aztecs-gl";
    aztecs-gl.flake = false;
    aztecs-glfw.url = "github:haruki7049/aztecs-glfw";
    aztecs-glfw.flake = false;
  };

  outputs =
    inputs:
    inputs.flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      imports = [
        inputs.treefmt-nix.flakeModule
        inputs.haskell-flake.flakeModule
      ];

      perSystem =
        {
          config,
          lib,
          pkgs,
          ...
        }:
        let
          nativeBuildInputs = [
            pkgs.nil # Nix LSP
          ];

          buildInputs = [
            pkgs.zlib
          ]
          ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
            pkgs.libGL
            pkgs.libGLU
            pkgs.libx11
            pkgs.libxi
            pkgs.libxrandr
            pkgs.libxxf86vm
            pkgs.libxcursor
            pkgs.libxinerama
          ];

          TENPO_FINAL_DRV = config.haskellProjects.default.outputs.packages.tenpo.package;
        in
        {
          treefmt = {
            projectRootFile = ".git/config";

            # Nix
            programs.nixfmt.enable = true;

            # Haskell
            programs.ormolu.enable = true;
            programs.cabal-fmt.enable = true;

            # GitHub Actions
            programs.actionlint.enable = true;

            # Markdown
            programs.mdformat.enable = true;
            # Keep the YAML front matter of agent skills (SKILL.md) intact
            programs.mdformat.plugins = ps: [ ps.mdformat-frontmatter ];

            # ShellScript
            programs.shellcheck.enable = true;
            programs.shfmt.enable = true;
          };

          haskellProjects.default = {
            basePackages = pkgs.haskell.packages.ghc912;

            packages = {
              aztecs.source = inputs.aztecs;
              aztecs-gl.source = inputs.aztecs-gl;
              aztecs-glfw.source = inputs.aztecs-glfw;
            };

            devShell = {
              enable = true;
              hlsCheck.enable = true;
              hoogle = true;
              tools = hp: {
                hspec-discover = hp.hspec-discover; # Hspec test discover & runner tool
              };

              mkShellArgs = {
                inherit buildInputs nativeBuildInputs;
              };
            };
          };

          # Build both packages (and run the tenpo-shared test suite) with `nix flake check`.
          checks = {
            tenpo = config.haskellProjects.default.outputs.packages.tenpo.package;
            tenpo-shared = config.haskellProjects.default.outputs.packages.tenpo-shared.package;
          };

          # packages.tenpo and etc are defined via haskell-flake.
          packages.default = TENPO_FINAL_DRV;
        };
    };
}
