# Every backup client has its own ssh key and repository passphrase. The
# public keys are published to a group that the server reads.
{
  fleet,
  kinds,
  lib,
  ...
}:
let
  authorizedKeys = "bunker-file-borgbackup-authorized-keys";
in
{
  hosts =
    lib.genAttrs (fleet.withTag "backup") (_: {
      files = {
        borgbackup-ssh = kinds.sshKey {
          scope = "host";
          publish.public-key = authorizedKeys;
        };
        borgbackup-repokey = kinds.passphrase {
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
