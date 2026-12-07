{
  config,
  kinds,
  mkKind,
  ...
}:
let
  inherit (config.groups.rsyncd) secrets;
in
{
  groups.rsyncd.secrets = {
    password = kinds.random { format = "base64"; };
    secrets-file = mkKind {
      inputs = { inherit (secrets) password; };
      script = ''
        echo "backup:$(cat "$in/password")" > "$out/value"
      '';
    };
  };

  # The password of the samba user thalheim.
  hosts.matchbox.consumers.samba-smbd.password = kinds.passphrase {
    words = 5;
    scope = "host";
  };

  hosts.matchbox.consumers.bunker-file-rsyncd-secrets."secrets-file@rsyncd" = secrets.secrets-file;
}
