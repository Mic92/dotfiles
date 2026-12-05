# The key pair of the iroh-ssh server of a host, see
# nixosModules/iroh-ssh.nix. No host runs it at the moment. To enable it
# on a host, add
#   hosts.<host>.consumers.iroh-ssh.key = kinds.irohSshKey { };
{ mkKind, pkgs, ... }:
{
  kinds.irohSshKey =
    args:
    mkKind (
      {
        scope = "host";
        outputs = [
          "value"
          "public-key"
        ];
        runtimeInputs = [ (pkgs.python3.withPackages (ps: [ ps.cryptography ])) ];
        # iroh-ssh stores its keys z-base-32 encoded.
        script = ''
          python3 ${./iroh-ssh-keygen.py} "$out/value" "$out/public-key"
        '';
      }
      // args
    );
}
