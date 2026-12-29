{
  self,
  inputs,
  ...
}: {
  flake.modules.homeManager.neovim = {
    pkgs,
    config,
    ...
  }: let
    # Formatter for OpenSCAD. Upstream ships no flake, and building from source
    # needs ANTLR codegen (parser is not committed), so use the release binary.
    scadformat = pkgs.stdenvNoCC.mkDerivation rec {
      pname = "scadformat";
      version = "0.10";
      src = pkgs.fetchzip {
        url = "https://github.com/hugheaves/scadformat/releases/download/v${version}/linux.zip";
        hash = "sha256-+5dkRuR6PhTxyOdqHlyw66mn8gCJi60OV6zgUqtL1Gw=";
        stripRoot = false;
      };
      nativeBuildInputs = [pkgs.autoPatchelfHook];
      buildInputs = [pkgs.stdenv.cc.cc.lib];
      installPhase = ''
        runHook preInstall
        install -Dm755 scadformat $out/bin/scadformat
        runHook postInstall
      '';
    };
  in {
    imports = [
      self.modules.homeManager.parinfer
    ];
    nixpkgs.overlays = [
      inputs.kotlin-lsp.overlays.default
    ];
    programs.neovim = {
      enable = true;

      extraLuaPackages = ps:
        with ps; [
          jsregexp # for luasnip
          toml-edit # toml parser
          lyaml # yaml parser
        ];
      extraPackages = with pkgs; [
        parinfer-rust
        tree-sitter # to build grammars from source
        nodejs_24

        lua-language-server # A language server for Lua
        nil #nix language server
        nixd # nix language server
        clojure-lsp
        slint-lsp
        kotlin-lsp
        rust-analyzer # rust language server
        dockerfile-language-server # docker language server
        basedpyright # python language server
        openscad-lsp
        scadformat # formatting openscad files

        alejandra # formatting nix
        shfmt # formatting shell scripts
        rustfmt # formatting rust

        golines # formatting long lines in go
        templ # formatting go templ files
        gopls # Go language server

        prettier # for formatting js, ts, css, html, json, yaml, markdown
        sql-formatter # formatting sql
        vim-language-server # Language server for Vim script

        yaml-language-server # A language server for YAML
        bash-language-server # A language server for Bash
        typescript-language-server # TypeScript & JavaScript Language Server
        vscode-langservers-extracted # Language servers extracted from VSCode, css mainly
        tailwindcss-language-server # Language server for Tailwind CSS
      ];

      plugins = with pkgs.vimPlugins; [
        parinfer-rust
        aniseed
        lazy-nvim
      ];
      sideloadInitLua = true;
      withPython3 = false;
      withRuby = false;
      withNodeJs = false;
    };
  };
}
