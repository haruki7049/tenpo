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
            pkgs.openal
            pkgs.freealut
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
            programs.hlint.enable = true;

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

            # Only executables included for tnepo's Nix derivation
            settings.tenpo.separateBinOutput = true;

            # The benchmarks are built, but not run, so that they do not rot.
            settings.tenpo-ecs.benchmark = true;
            settings.tenpo-ecs-transform.benchmark = true;
            settings.tenpo-ecs-glfw.benchmark = true;
            settings.tenpo-ecs-gl.benchmark = true;
            settings.tenpo-wasm.benchmark = true;

            # On darwin, OpenAL.cabal links Apple's OpenAL.framework, while
            # freealut links openal-soft. Mixing the two leaves the AL calls
            # without a current context, so link openal-soft here as well.
            settings.OpenAL = lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
              custom = pkgs.haskell.lib.compose.overrideCabal (drv: {
                postPatch = (drv.postPatch or "") + ''
                  substituteInPlace OpenAL.cabal \
                    --replace-fail "frameworks: OpenAL" "extra-libraries: openal"
                '';
              });
            };

            devShell = {
              enable = true;
              hoogle = true;
              benchmark = true;
              mkShellArgs = {
                inherit buildInputs nativeBuildInputs;
              };
            };
          };

          # packages.tenpo and etc are defined via haskell-flake.
          packages.default = TENPO_FINAL_DRV;
        };
    };
}
