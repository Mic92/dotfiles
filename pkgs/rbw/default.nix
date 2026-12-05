{ rbw }:
rbw.overrideAttrs (old: {
  patches = (old.patches or [ ]) ++ [
    # Vaultwarden >= 1.37 rejects cipher create/update without encryptedFor
    # (HTTP 422). Rebased onto the item-key-edit patch from our nixpkgs fork.
    # https://github.com/doy/rbw/pull/386
    ./encrypted-for.patch
  ];
})
