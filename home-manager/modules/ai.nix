{
  pkgs,
  lib,
  self,
  inputs,
  ...
}:
let
  aiTools = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system};
  selfPkgs = self.packages.${pkgs.stdenv.hostPlatform.system};
  micsSkillsPkgs = inputs.mics-skills.packages.${pkgs.stdenv.hostPlatform.system};
  nixbot-cli = inputs.nixbot.packages.${pkgs.stdenv.hostPlatform.system}.nixbot-cli;

  # Interpreter for the pi-agent-extensions python tool, wired up via
  # ~/.config/pi-agent-extensions/python/config.json below.
  piPython = pkgs.python3.withPackages (ps: [
    ps.matplotlib
    ps.pexpect
    ps.plumbum
    ps.polars
    ps.pyelftools
    ps.requests
  ]);

  # On Darwin llm-agents ships the prebuilt release binary, so the source
  # patch can only be applied on Linux.
  herdrPackage =
    if pkgs.stdenv.hostPlatform.isDarwin then
      aiTools.herdr
    else
      aiTools.herdr.overrideAttrs (old: {
        # remote.ssh_command plus stall-tolerant reconnects, maintained in
        # herdr-eternal against the same herdr release.
        patches =
          (old.patches or [ ])
          ++ map (name: "${inputs.herdr-eternal}/nix/patches/${name}") (
            builtins.attrNames (builtins.readDir "${inputs.herdr-eternal}/nix/patches")
          );
      });

  # herdr-app's shipped layouts and mods are read-only and clones never get
  # upstream updates, so derive the personal variants from the packaged
  # source instead: a tab bar that labels unnamed tabs with their program
  # (tmux's automatic-rename). The layout using them is vendored in
  # home/.config/herdr-app/layouts/mic92.json.
  herdrAppSrc = aiTools.herdr-app.src;
  # mods/copy-mode's ctrl-v needs a rectangular terminal.select.
  # zsh reads the XTVERSION reply to skip auto-starting herdr/tmux, also
  # over ssh.
  herdrCore = aiTools.herdr-core.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./herdr-core-xtversion.patch ];
  });
  herdrApp = (aiTools.herdr-app.override { herdr-core = herdrCore; }).overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./herdr-app-block-selection.patch ];
  });
  herdrTabs = pkgs.runCommand "herdr-app-tabs-auto" { } ''
    cp -r ${herdrAppSrc}/defaults/mods/tabs $out
    chmod -R u+w $out
    substituteInPlace $out/main.js --replace-fail \
      'const name = label(c, lead);' \
      'const name = c.named ? label(c, lead) : `''${c.index} ''${label(c, lead)}`;'
  '';
  # The agents list without program icons: every row is pi anyway.
  # herdr-app keeps per-machine state (zoom, layout options) in its settings,
  # so the live file is a merge instead of a symlink into this repo.
  herdrAppSettings = pkgs.writeShellScript "herdr-app-settings" ''
    live=''${XDG_CONFIG_HOME:-$HOME/.config}/herdr-app/settings.json
    if [ -e "$live" ]; then
      ${lib.getExe pkgs.jq} -s '.[0] * .[1]' "$live" ${./herdr/app-settings.json} > "$live.new"
      mv "$live.new" "$live"
    else
      # -L: a dangling symlink into the repo would be written through
      [ ! -L "$live" ] || rm "$live"
      install -Dm644 ${./herdr/app-settings.json} "$live"
    fi
  '';
  herdrAgents = pkgs.runCommand "herdr-app-agents-plain" { } ''
    cp -r ${herdrAppSrc}/defaults/mods/agents $out
    chmod -R u+w $out
    substituteInPlace $out/main.js --replace-fail \
      'if (!p?.icon) return null;' 'return null;'
  '';
in
{
  imports = [
    inputs.mics-skills.homeModules.default
    ./librewolf.nix
    ./herdr
  ];

  programs.herdr = {
    enable = true;
    package = herdrPackage;
    plugins = [
      selfPkgs.herdr-pluck
      selfPkgs.herdr-sesh
      selfPkgs.herdr-autoname
      selfPkgs.herdr-autospace
    ];
  };

  xdg.configFile."herdr/autoname-hook.zsh".source = "${selfPkgs.herdr-autoname}/shell/hook.zsh";

  # tmux-thumbs replacement: match sri and sha256 hashes for nix (@thumbs-regexp-1)
  xdg.configFile."herdr/plugins/config/rmarganti.herdr-pluck/config.toml".text = ''
    # OSC 52: wl-copy dies with the picker pane before the clipboard is read
    clipboard = "osc52"

    [[patterns]]
    name = "nix-hash"
    regex = '(sha256-[0-9a-zA-Z=/+]{44}|[0-9a-f]{7,40}|[0-9a-z]{52})'
  '';

  programs.mics-skills = {
    enable = true;
    package = micsSkillsPkgs // {
      # Use our msmtp wrapper that saves to Sent folder
      calendar-cli = micsSkillsPkgs.calendar-cli.override {
        msmtp = selfPkgs.msmtp-with-sent;
      };
    };
    skills = [
      "browser-cli"
      "calendar-cli"
      "context7-cli"
      "db-cli"
      "gmaps-cli"
      "kagi-search"
      "screenshot-cli"
    ];
  };

  # herdr's Pi integration: reports agent state/session to herdr.
  home.file.".pi/agent/extensions/herdr-agent-state.ts".source =
    "${herdrPackage.src}/src/integration/assets/pi/herdr-agent-state.ts";

  # herdr's official agent skill: spawn panes/worktrees/agents from inside a
  # herdr pane and wait for their results.
  home.file.".claude/skills/herdr/SKILL.md".source = "${herdrPackage.src}/SKILL.md";

  # Stub that points agents at `hc --skill` / `herdr-app --skill`, which
  # always match the installed versions.
  # Copied out so the 90MB source tree stays out of the profile closure.
  home.file.".claude/skills/herdr-core".source = pkgs.runCommand "herdr-core-skill" { } ''
    cp -r ${aiTools.herdr-core.src}/skills/herdr-core $out
  '';

  home.activation.herdrAppSettings = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    run ${herdrAppSettings}
  '';

  # recursive: the app writes jsconfig.json and .d.ts files next to each mod.
  xdg.configFile."herdr-app/mods/tabs-auto" = {
    source = herdrTabs;
    recursive = true;
  };
  xdg.configFile."herdr-app/mods/agents-plain" = {
    source = herdrAgents;
    recursive = true;
  };

  # nixbot-cli (nbo) ships its agent skill alongside the binary
  home.file.".claude/skills/nixbot-cli".source = "${nixbot-cli}/share/skills/nixbot-cli";

  # git-surgeon ships a skill teaching agents how to use its git primitives.
  home.file.".claude/skills/git-surgeon".source =
    "${aiTools.git-surgeon}/share/git-surgeon/skills/git-surgeon";

  # agent-slack keeps its skill (plus references/) only in the source tree.
  home.file.".claude/skills/agent-slack".source = "${aiTools.agent-slack.src}/skills/agent-slack";

  # macOS-only profiler wrapper; both the skill and the binary are gated so
  # the Linux home profile doesn't pull in a darwin-only derivation.
  home.file.".claude/skills/macprof/SKILL.md" = lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
    source = ../../pkgs/macprof/SKILL.md;
  };

  # interpreter + tool prompt for the pi-agent-extensions python tool
  xdg.configFile."pi-agent-extensions/python/config.json" = {
    # replaces the hand-written file from before this was managed here
    force = true;
    text = builtins.toJSON {
      python = "${piPython}/bin/python3";
      prompt = "Available besides stdlib: polars, matplotlib, requests, plumbum, pexpect, pyelftools. Drive interactive programs (ssh, REPLs, debuggers) with pexpect: child = pexpect.spawn(cmd, encoding='utf-8') persists across calls, always pass timeout= to expect().";
    };
  };

  home.packages = [
    nixbot-cli
    selfPkgs.claude-code
    selfPkgs.pim
    selfPkgs.pi
    aiTools.tuicr
    aiTools.openspec
    aiTools.ccstatusline
    aiTools.git-surgeon
    aiTools.agent-slack
    aiTools.jscpd
    herdrApp
    # hc: herdr-app only puts it on its own PATH
    herdrCore
    # interpreter for the pi-agent-extensions nushell tool
    pkgs.nushell
  ]
  ++ lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
    selfPkgs.macprof
  ];
}
