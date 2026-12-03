# Every backup client has its own ssh key and repository passphrase. The
# public keys are published to a group that the server reads.
{ kinds, lib, ... }:
let
  fleet = import ../machines/fleet.nix;
  authorizedKeys = "bunker-file-borgbackup-authorized-keys";
in
{
  hosts =
    lib.genAttrs (fleet.withTag "backup") (_: {
      consumers = {
        bunker-file-borgbackup-ssh.value = kinds.sshKey {
          scope = "host";
          publish.public-key = authorizedKeys;
        };
        bunker-file-borgbackup-repokey.value = kinds.passphrase {
          words = 6;
          scope = "host";
        };
      };
    })
    // {
      ${fleet.borgbackup.server} = { };
    };

  groups.${authorizedKeys}.grants.${fleet.borgbackup.server} = "r";
}
