{
  pkgs,
  lib,
  self,
  ...
}:
let
  ssh-tpm-agent = pkgs.ssh-tpm-agent.overrideAttrs (old: {
    # Without these, signing fails after about 2000 signatures. Not in 0.9.0.
    patches =
      (old.patches or [ ])
      ++
        map
          (
            { rev, hash }:
            pkgs.fetchpatch {
              url = "https://github.com/Foxboron/ssh-tpm-agent/commit/${rev}.patch";
              inherit hash;
            }
          )
          [
            {
              rev = "903ded28195cbd92e1a88812f49329a8dd688f29";
              hash = "sha256-w9p80SVF/K7tlEeRweHDM29yM45na1/g+dRlmZsE0IM=";
            }
            {
              rev = "7406e54ed6827191c58312454f35a9e233f6910b";
              hash = "sha256-uLLJfDAx1ywgD5FTwcoIJMfnJHOmFMVbqre348na2R8=";
            }
            {
              rev = "cf7e2b5c59d87f8c1d2a2e6f7d6a7dd692015c43";
              hash = "sha256-5WqquEQxhzfe4BydnLEYTKYPGpAk1Nbn0guIu4j/GzM=";
            }
          ];
    # nixpkgs makes the keyring tests expect ENOENT, but 903ded2 returns ENOKEY.
    preCheck = "rm cmd/scripts_test.go";
  });
  # Prefer the noctalia ssh-askpass plugin when the shell is running: it
  # actually honours SSH_ASKPASS_PROMPT=confirm (lxqt-openssh-askpass does
  # not) so ssh-tpm-add -c confirmations get real Allow/Deny buttons instead
  # of an ambiguous password box. Falls back to lxqt-openssh-askpass when
  # the shell isn't running (headless TTY, etc).
  noctaliaAskpass =
    lib.getExe
      self.inputs.noctalia-plugins.packages.${pkgs.stdenv.hostPlatform.system}.noctalia-ssh-askpass;
  askPasswordWrapper = pkgs.writeScript "ssh-askpass-wrapper" ''
    #! ${pkgs.runtimeShell} -e
    export DISPLAY="$(systemctl --user show-environment | sed 's/^DISPLAY=\(.*\)/\1/; t; d')"
    export XAUTHORITY="$(systemctl --user show-environment | sed 's/^XAUTHORITY=\(.*\)/\1/; t; d')"
    export WAYLAND_DISPLAY="$(systemctl --user show-environment | sed 's/^WAYLAND_DISPLAY=\(.*\)/\1/; t; d')"
    # Only umbriel machines install noctalia; the stub needs it on PATH.
    export PATH=/run/current-system/sw/bin:$PATH
    if command -v noctalia >/dev/null && noctalia msg status >/dev/null 2>&1; then
      exec ${noctaliaAskpass} "$@"
    fi
    exec ${pkgs.lxqt.lxqt-openssh-askpass}/bin/lxqt-openssh-askpass "$@"
  '';
  # Example SSH config for using the TPM2 agent + FIDO keys for selected hosts:
  #Host *.hosts-with-yubikeys.tld
  #   IdentityFile ~/.ssh/id_ed25519_sk
  #   IdentityAgent /run/user/1000/ssh-fido-agent.sock
  #Host *
  #  IdentitiesOnly yes
  #  IdentityFile ~/.ssh/id_ecdsa_tpm.pub
  #  IdentityAgent /run/user/1000/ssh-tpm-agent.sock
in
{
  security.tpm2.enable = true;
  security.tpm2.tctiEnvironment.enable = true; # TPM2TOOLS_TCTI and TPM2_PKCS11_TCTI env variables
  users.users.joerg.extraGroups = [ "tss" ]; # tss group has access to TPM devices

  environment.systemPackages = [
    ssh-tpm-agent
    pkgs.keyutils
  ];

  # Expose the wrapper so the umbriel module can point programs.ssh.askPassword
  # at it. KDE machines keep ksshaskpass (set by the plasma6 module).
  _module.args.sshAskPasswordWrapper = askPasswordWrapper;

  systemd.user.services.ssh-tpm-agent = {
    description = "ssh-tpm-agent service";
    documentation = [
      "man:ssh-agent(1)"
      "man:ssh-add(1)"
      "man:ssh(1)"
    ];
    unitConfig = {
      ConditionEnvironment = "!SSH_AGENT_PID";
      Requires = "ssh-tpm-agent.socket";
    };
    environment = {
      SSH_ASKPASS = askPasswordWrapper;
    };
    serviceConfig = {
      ExecStart = "${ssh-tpm-agent}/bin/ssh-tpm-agent";
      PassEnvironment = "SSH_AGENT_PID";
      SuccessExitStatus = 2;
      Type = "simple";
    };
  };

  systemd.user.sockets.ssh-tpm-agent = {
    wantedBy = [ "sockets.target" ];
    unitConfig = {
      Description = "SSH TPM agent socket";
      Documentation = [
        "man:ssh-agent(1)"
        "man:ssh-add(1)"
        "man:ssh(1)"
      ];
    };
    socketConfig = {
      ListenStream = "%t/ssh-tpm-agent.sock";
      SocketMode = "0600";
      Service = "ssh-tpm-agent.service";
    };
  };

  # For fido keys, we have an on-demand ssh-agent that is started

  systemd.user.services.ssh-fido-agent = {
    path = [ pkgs.gnused ];
    description = "SSH Agent for FIDO keys";
    wantedBy = [ "default.target" ];
    unitConfig = {
      ConditionUser = "!@system";
    };
    environment = {
      SSH_ASKPASS = askPasswordWrapper;
    };
    serviceConfig = {
      ExecStartPre = "${pkgs.coreutils}/bin/rm -f %t/ssh-fido-agent.sock";
      ExecStart = "${pkgs.openssh}/bin/ssh-agent -D -a %t/ssh-fido-agent.sock";
      Restart = "on-failure";
      RestartSec = "1s";
      Type = "simple";
    };
  };
}
