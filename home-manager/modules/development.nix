{ pkgs, lib, config, ... }:
{
  # Vim/Neovim configuration
  programs.vim.enable = true;
  programs.neovim = {
    enable = true;
    # package = pkgs.unstable.neovim;
    withPython3 = true;
    withRuby = true;
    extraPython3Packages = ps: with ps; [ sympy pynvim ];
    extraPackages = with pkgs; [
      tree-sitter
      ripgrep
      fd
      haskellPackages.fast-tags
      # haskellPackages.agda-language-server
      haskellPackages.haskell-debug-adapter
      haskellPackages.ghci-dap
      pyright
      haskell-language-server
      unstable.tinymist
      lua-language-server
      rust-analyzer
      # java-language-server
      # clojure-lsp
      # metals
      typescript-language-server
      bash-language-server
      asm-lsp
      nixd
    ];
  };
  xdg.configFile."nvim/ftdetect" = config.util.dotFileMut "nvim/ftdetect";
  xdg.configFile."nvim/syntax" = config.util.dotFileMut "nvim/syntax";
  xdg.configFile."nvim/snippets" = config.util.dotFileMut "nvim/snippets";
  xdg.configFile."nvim/after" = config.util.dotFileMut "nvim/after";
  xdg.configFile."nvim/spell" = config.util.dotFileMut "nvim/spell";
  xdg.configFile."nvim/lua/setup" = config.util.dotFileMut "nvim/lua/setup";
  xdg.configFile."nvim/lua/colors.lua".text = config.util.toLua ''
    local M = {}
  '' config.colors + ''
    return M
  '';
  xdg.configFile."nvim/init.lua" = config.util.dotFileMut "nvim/init.lua";
  xdg.configFile."nvim/lazy-lock.json" = config.util.dotFileMut "nvim/lazy-lock.json";

  # programs.antigravity-cli = {
  #   enable = true;
  #   package = pkgs.unstable.antigravity-cli;
  # };

  programs.opencode = {
    enable = true;
    package = pkgs.unstable.opencode;
  };

  # Libraries configuration
  xdg.dataFile = builtins.listToAttrs (
    # Typst libraries
    lib.lists.flatten (lib.lists.forEach
      (lib.filesystem.listFilesRecursive ../src/typst-libraries)
      (filename:
        let
          strname = toString filename;
          last = lib.lists.last (lib.strings.splitString "/" strname);
          base = lib.lists.head (lib.strings.splitString "." last);
        in [
          {
            name = "typst/packages/local/" + base + "/0.0.0/main.typ";
            value = config.util.dotFileMut ("typst-libraries/" + baseNameOf filename);
          }
          {
            name = "typst/packages/local/" + base + "/0.0.0/typst.toml";
            value = {
              text = ''
                [package]
                name = "${base}"
                version = "0.0.0"
                entrypoint = "main.typ"
                authors = ["Roman Maksimovich"]
              '';
            };
          }
        ]
      )
    )
  ) // {
    # LaTeX libraries
    "latex" = config.util.dotFileMut "latex-libraries";
  };

  # haskeline config
  home.file.".haskeline" = config.util.dotFileMut "haskeline";

  # Asymptote configuration
  # home.file.".asy/config.asy" = config.util.dotFileMut "config.asy";
  xdg.configFile."asymptote/config.asy" = config.util.dotFileMut "config.asy";

  # R configuration
  home.file.".Rprofile" = config.util.dotFileMut "Rprofile";

  # GHCi configuration
  home.file.".ghci" = config.util.dotFileMut "ghci";

  xdg.configFile."cabal/config" = config.util.dotFileMut "cabal/config";

  programs = {
    git = {
      enable = true;
      settings = {
        init.defaultBranch = "master";
        user.name = "Roman Maksimovich";
        user.email = "r.a.maksimovich@gmail.com";
        alias = {
          install = ''
            !f() { git clone https://github.com/thornoar/$1.git /home/ramak/projects/$1; }; f'';
        };
      };
    };
    gh = { enable = true; };
  };

  home.packages = (with pkgs; [
    # Python
    (unstable.python3.withPackages (ps: with ps; [
      ipython
      sympy
      numpy
      # ollama
      # openai
      mutagen
      # requests
      # beautifulsoup4
      manim
      # manim-slides
    ]))
    sage
    # unstable.manim

    # # R
    # (rWrapper.override {
    #   packages = with rPackages; [
    #     languageserver ggplot2 dplyr xts pracma latex2exp
    #   ];
    # })

    # Haskell
    (haskellPackages.ghcWithPackages (hspkgs: with hspkgs; [
      QuickCheck
      haskeline
      vector
    ]))
    cabal-install
    haskellPackages.cabal-clean
    haskellPackages.hoogle

    # LaTeX
    (texlive.combine { inherit (texlive) scheme-full; })
    texlab

    # Typst
    unstable.typst

    # C/C++
    clang
    clang-tools
    glibc
    # glibc.src
    glibc.static
    # minimal-bootstrap.musl-static
    cmake
    lld
    # llvmPackages.bintools-unwrapped

    # Lua
    lua5_1
    # luarocks

    # # Go
    # go

    # # Julia
    # julia

    # Rust
    cargo
    unstable.rustc
    unstable.rustfmt
    evcxr

    # Java and Android
    openjdk17
    # jdk8
    android-studio
    android-studio-tools
    # androidenv.androidPkgs.androidsdk

    # # Clojure
    # leiningen
    # clojure

    # Scala
    # scala
    # scala-cli
    # sbt

    # Node packages

    # Assembly
    nasm
    wabt
    wasmtime

    # Nix
    nixfmt
    # manix
    nix-output-monitor
    nvd

    # Proof assistants
    (coq.withPackages (ps: with ps; [
      stdlib
      mathcomp
      mathcomp-analysis
      coq-lsp
    ]))
    # rocq-core
    # rocqPackages.stdlib
    # coq
    # coqPackages.stdlib
    # agda
    lean4

    # Ocaml
    # ocaml

    # Other development tools
    libffi
    libtool
    gnumake
    jq
    upx
    pkg-config
    pstree
    fzf
    shellcheck
    ghostscript
    pdf2svg
    nodejs
    pastel
    tealdeer
    coursier
    cloc
    bc
    # zlib
    gdb
    bison
    flex
    libz
    rsbkb
    ripgrep

    codex
    qwen-code
    pi-coding-agent
    github-copilot-cli
    # claude-code
    # unstable.opencode
    # gemini-cli
    # antigravity
  ]);
}
