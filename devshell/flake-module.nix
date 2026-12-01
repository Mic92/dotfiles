{
  pkgs,
  lib,
  inputs',
  self,
  ...
}:
let
  shellExcludes = [
    "gdb/*"
    "zsh/*"
  ];
  lispIncludes = [
    "pkgs/voice-assistant/brain/*.lisp"
    "pkgs/voice-assistant/brain/*.asd"
  ];

  treefmt = pkgs.treefmt.withConfig {
    name = "treefmt";

    # Used to find the project root
    settings.tree-root-file = ".git/config";

    settings.formatter = {
      terraform = {
        command = lib.getExe pkgs.opentofu;
        options = [ "fmt" ];
        includes = [
          "*.tf"
          "*.tfvars"
          "*.tftest.hcl"
        ];
      };
      hclfmt = {
        command = lib.getExe pkgs.hclfmt;
        options = [ "-w" ];
        includes = [ "*.hcl" ];
      };
      yamlfmt = {
        command = lib.getExe pkgs.yamlfmt;
        includes = [
          "*.yaml"
          "*.yml"
        ];
      };
      actionlint = {
        command = lib.getExe pkgs.actionlint;
        includes = [
          ".github/workflows/*.yml"
          ".github/workflows/*.yaml"
        ];
      };
      ty =
        let
          python = pkgs.python3.withPackages (ps: [
            ps.dbus-python
            ps.keyring
          ]);
        in
        {
          command = lib.getExe (
            pkgs.writeShellApplication {
              name = "ty-check";
              runtimeInputs = [ pkgs.ty ];
              text = ''
                ty check --error-on-warning --python ${python} "$@"
              '';
            }
          );
          includes = [
            "openwrt/*.py"
            "pkgs/merge-when-green/*.py"
            "pkgs/systemctl/*.py"
            "pkgs/rbw_pinentry/*.py"
            "nixosModules/niri/kwallet-tpm/*.py"
            "machines/turingmachine/modules/networkmanager/*.py"
          ];
        };
      deadnix = {
        command = lib.getExe pkgs.deadnix;
        options = [ "--edit" ];
        includes = [ "*.nix" ];
      };

      # Keep transitive flake inputs deduplicated. `--no-lock` because the
      # formatting check runs inside the nix sandbox where `nix flake lock`
      # has no network; relock happens via the regular update workflow.
      flake-edit = {
        command = lib.getExe pkgs.flake-edit;
        options = [
          "--non-interactive"
          "--no-lock"
          "follow"
        ];
        includes = [ "flake.nix" ];
      };

      lisp-indent = {
        command = lib.getExe' (pkgs.callPackage ../pkgs/lisp-indent { }) "lisp-indent";
        includes = lispIncludes;
      };
      mallet = {
        command = lib.getExe' (pkgs.callPackage ../pkgs/mallet { }) "mallet";
        includes = lispIncludes;
        excludes = [ "pkgs/voice-assistant/brain/.mallet.lisp" ];
        priority = 1;
      };

      stylua = {
        command = lib.getExe pkgs.stylua;
        includes = [
          "*.lua"
          "*.luau"
        ];
      };

      # Typecheck noctalia plugins against the plugin API definitions. Strict
      # mode comes from .luaurc; per-file opt-outs would defeat it.
      luau-check = {
        command = lib.getExe (
          pkgs.writeShellApplication {
            name = "luau-check";
            runtimeInputs = [
              pkgs.gnugrep
              pkgs.luau-lsp
            ];
            text =
              let
                inherit (pkgs.callPackage ../home-manager/modules/noctalia/plugin-sources.nix { }) apiDefinitions;
              in
              ''
                if grep -n -E '^--!(nonstrict|nocheck)' "$@"; then
                  echo "luau-check: files must stay --!strict" >&2
                  exit 1
                fi
                luau-lsp analyze --definitions=${apiDefinitions} "$@"
              '';
          }
        );
        includes = [ "*.luau" ];
      };
      clang-format = {
        command = lib.getExe' pkgs.clang-tools "clang-format";
        options = [ "-i" ];
        includes = [
          "*.c"
          "*.cc"
          "*.cpp"
          "*.h"
          "*.hh"
          "*.hpp"
          "*.glsl"
        ];
      };
      deno = {
        command = lib.getExe pkgs.deno;
        options = [ "fmt" ];
        includes = [
          "*.css"
          "*.html"
          "*.js"
          "*.json"
          "*.jsonc"
          "*.jsx"
          "*.less"
          "*.markdown"
          "*.md"
          "*.sass"
          "*.scss"
          "*.ts"
          "*.tsx"
          "*.yaml"
          "*.yml"
        ];
        excludes = [
          # Jinja2 templates use {% ... %} / {{ ... }} which deno fmt rejects.
          "pkgs/minihydra/src/minihydra/templates/*.html"
        ];
      };
      nixfmt = {
        command = lib.getExe pkgs.nixfmt-rs;
        includes = [ "*.nix" ];
      };
      shellcheck = {
        command = lib.getExe pkgs.shellcheck;
        options = [
          "--external-sources"
          "--source-path=SCRIPTDIR"
        ];
        includes = [
          "*.sh"
          "*.bash"
          "*.envrc"
          "*.envrc.*"
        ];
        excludes = shellExcludes;
      };
      shfmt = {
        command = lib.getExe pkgs.shfmt;
        options = [
          "-w"
          "-i"
          "2"
          "-s"
        ];
        includes = [
          "*.sh"
          "*.bash"
          "*.envrc"
          "*.envrc.*"
          "*.bashrc"
          "*.bash_profile"
          "*.bashrc.load"
        ];
        excludes = shellExcludes;
      };
      rustfmt = {
        command = lib.getExe pkgs.rustfmt;
        options = [
          "--config"
          "skip_children=true"
          "--edition"
          "2024"
        ];
        includes = [ "*.rs" ];
      };
      ruff-check = {
        command = lib.getExe pkgs.ruff;
        options = [
          "check"
          "--fix"
        ];
        includes = [
          "*.py"
          "*.pyi"
        ];
        excludes = shellExcludes ++ [
          "home/.config/qtile/*"
          "home/.emacs/*"
          # bug in ruff
          "home/.config/shell_gpt/functions/execute_shell.py"
        ];
      };
      ruff-format = {
        command = lib.getExe pkgs.ruff;
        options = [ "format" ];
        includes = [
          "*.py"
          "*.pyi"
        ];
        excludes = shellExcludes;
      };
    };

    settings.excludes = [
      "sops/*"
      "vars/*"
      "zsh/*"
      "home/.zsh-*"
      "home/.fast-syntax-highlighting"
      "home/.config/nixpkgs"
      "home/.gef-*"
      "terraform.tfstate"
      "*.tfvars.sops.json"
      "gdb/*"
      "*nixos-vars.json"
      "*/secrets.yaml"
      "*/secrets.yml"
      "machines/*/facts/*"
      "darwin/*/*.yml"
      "*/facter.json"
      "*.pub"
      "*.pem"
      "*.conf"
      "*.sieve"
      "*.patch"
      "*.zone"
      "*.lock"
      "*.age"
      "*.fish"
      "*.txt"
      "*.toml"
      "*.vim"
      "*.el"
      "*.config"
      "*.png"
      "*.jpg"
      "*.jpeg"
      "*.gif"
      "*.svg"
      "*.ico"
      "home/.gdbinit-gef.py"
      "home/.emacs.d/templates/*"
      "home/.doom.d/snippets/*"
      "*/secrets.enc.json"
      "*/lazy-lock.json"

      "*.gitignore"
      "*.gitmodules"
      "home-manager/modules/waybar.css"
      "home/.Xresources"
      "home/.agignore"
      "home/.config/autorandr/*"
      "home/.config/bat/*"
      "home/.config/dunst/dunstrc"
      "home/.config/foot/foot.ini"
      "home/.config/htop/htoprc"
      "home/.config/kanshi/config"
      "home/.config/nvim/treesitter-rev"
      "home/.config/river/init"
      "home/.config/rofi/*"
      "home/.dircolors.*"
      "home/.direnvrc"
      "home/.gdbinit"
      "home/.gef.rc"
      "home/.gemrc"
      "home/.gitattributes"
      "home/.gitconfig"
      "home/.gitignore"
      "home/.hgrc"
      "home/.irbrc"
      "home/.mbsyncrc"
      "home/.mpv/config"
      "home/.ncmpcpp/config"
      "home/.ncmpcpp/keys"
      "home/.parallel/will-cite"
      "home/.pryrc"
      "home/.psqlrc"
      "home/.radare2rc"
      "home/.ruby-agignore"
      "home/.spacemacs"
      "home/.tigrc"
      "home/.vimrc"
      "home/.xinitrc"
      "home/.zsh-termsupport"
      "home/.zshrc"
      "home/.fish-pure"
      "fish/*"
      "home/bin/*"
      "machines/eve/pkgs/logo.png"
      "machines/turingmachine/modules/vpn-il1-standard.ovpn"
      "machines/turingmachine/thermal-conf.xml.auto"
      "openwrt/Justfile"
      "openwrt/bin/nix-uci"
      "openwrt/setup.cfg"

      "package-lock.json"
      "go.mod"
      "go.sum"
      ".gitattributes"
      ".hgignore"
      ".svnignore"
      "LICENSE"
    ];
  };
in
{
  # Definitions like this are entirely equivalent to the ones
  # you may have directly in flake.nix.
  devShells.default = pkgs.mkShellNoCC {
    nativeBuildInputs = [
      pkgs.python3.pkgs.invoke
      pkgs.python3.pkgs.deploykit
      inputs'.clan-core.default
      # FIXME: clan-app currently fails to build due to webview-nightly compilation issues
      # with the latest nixpkgs. Re-enable once the upstream issue is resolved.
      # inputs'.clan-core.clan-app
    ]
    ++ lib.optionals (!pkgs.stdenv.hostPlatform.isDarwin) [
      pkgs.bubblewrap
    ];
  };

  formatter = treefmt;
  checks.formatting = treefmt.check self;
}
