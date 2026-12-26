# Certificate authorities on eve. A public certificate that the
# configuration needs at evaluation time is committed next to its module.
{
  config,
  inputs,
  mkKind,
  pkgs,
  ...
}:
let
  inherit (config) groups;
  step = ./modules/step-ca;
  # lassulus commits a CSR per worker, so the keys stay on his machines.
  lassulusWorker =
    host:
    let
      csr = ./modules/tribuchet/lassulus + "/${host}.csr";
    in
    mkKind {
      inputs.ca = groups.tribuchet.secrets.ca;
      # Committed through ship.publicFiles in modules/tribuchet.nix.
      publish.value = "public";
      # Sign again when the CSR changes.
      validation = builtins.hashFile "sha256" csr;
      runtimeInputs = [ pkgs.openssl ];
      script = ''
        printf 'subjectAltName=DNS:${host}.lassul.us\nextendedKeyUsage=clientAuth\n' > ext
        openssl x509 -req -in ${csr} -CA "$in/ca.crt" -CAkey "$in/ca" \
          -set_serial "0x$(openssl rand -hex 16)" -days 730 -extfile ext -out "$out/value"
      '';
    };
in
{
  # Only the renew effect reads the root key, no unit on eve loads it.
  # Its certificate is machines/eve/modules/step-ca/ca.crt.
  groups.step-ca-root.secrets.ca = mkKind {
    outputs = [
      "value"
      "crt"
    ];
    # Hosts can read the certificate there to compare it with ca.crt.
    publish.crt = "public";
    runtimeInputs = [ pkgs.step-cli ];
    script = ''
      step certificate create --template ${step + "/root.tmpl"} "Krebs Root CA" "$out/crt" "$out/value" \
        --kty EC --curve P-256 --not-after 87600h --no-password --insecure
    '';
  };

  # The certificate for this key is machines/eve/modules/step-ca/intermediate.crt.
  # The effect renew-step-intermediate in checks/effects.nix signs a new
  # one before the old one expires.
  groups.step-ca.secrets.intermediate-key = mkKind {
    runtimeInputs = [ pkgs.step-cli ];
    script = ''
      step crypto keypair --kty EC --curve P-256 --no-password --insecure pub "$out/value"
    '';
  };

  groups.mtls-cache.secrets = {
    ca = mkKind {
      outputs = [
        "value"
        "crt"
      ];
      runtimeInputs = [ pkgs.openssl ];
      script = ''
        openssl ecparam -genkey -name prime256v1 -out "$out/value"
        openssl req -new -x509 -days 3650 -key "$out/value" -out "$out/crt" \
          -subj "/CN=cache2.thalheim.io CA"
      '';
    };
    # For testing. No unit loads it.
    client = mkKind {
      outputs = [
        "value"
        "crt"
      ];
      inputs.ca = groups.mtls-cache.secrets.ca;
      runtimeInputs = [ pkgs.openssl ];
      script = ''
        openssl ecparam -genkey -name prime256v1 -out "$out/value"
        openssl req -new -key "$out/value" -out client.csr -subj "/CN=nix-client"
        openssl x509 -req -in client.csr -CA "$in/ca.crt" -CAkey "$in/ca" -CAcreateserial \
          -out "$out/crt" -days 3650
      '';
    };
  };

  # The CA, the key pair of the hub and the key pair of the workers. The
  # workers in doctor-cluster-config use worker-crt and worker-key.
  groups.tribuchet.secrets.ca = mkKind {
    outputs = [
      "value"
      "crt"
      "hub-crt"
      "hub-key"
      "worker-crt"
      "worker-key"
    ];
    runtimeInputs = [ inputs.tribuchet.packages.${pkgs.stdenv.hostPlatform.system}.default ];
    # The name in the hub certificate must be the address that workers dial.
    script = ''
      tribuchet ca init --dir .
      tribuchet ca issue eve.thalheim.io --dir .
      tribuchet ca issue worker --dir .
      mv ca.key "$out/value"
      mv ca.crt "$out/crt"
      mv eve.thalheim.io.crt "$out/hub-crt"
      mv eve.thalheim.io.key "$out/hub-key"
      mv worker.crt "$out/worker-crt"
      mv worker.key "$out/worker-key"
    '';
  };

  groups.tribuchet-atlas.secrets.crt = lassulusWorker "atlas";
  groups.tribuchet-hephaestus.secrets.crt = lassulusWorker "hephaestus";

  hosts.eve.files = {
    step-ca-intermediate-key = groups.step-ca.secrets.intermediate-key;
    mtls-cache-ca = {
      secret = groups.mtls-cache.secrets.ca;
      output = "crt";
    };
    tribuchet-ca = {
      secret = groups.tribuchet.secrets.ca;
      output = "crt";
    };
    tribuchet-hub-crt = {
      secret = groups.tribuchet.secrets.ca;
      output = "hub-crt";
    };
    tribuchet-hub-key = {
      secret = groups.tribuchet.secrets.ca;
      output = "hub-key";
    };
  };

  hosts.eve.consumers = {
    # What the effect renew-step-intermediate needs to sign a certificate.
    nixbot."effects-secret__github_colon_Mic92_slash_dotfiles" = mkKind {
      inputs = {
        ca = groups.step-ca-root.secrets.ca;
        intermediate-key = groups.step-ca.secrets.intermediate-key;
      };
      runtimeInputs = [ pkgs.jq ];
      script = ''
        jq -n --rawfile ca_crt "$in/ca.crt" --rawfile ca_key "$in/ca" \
          --rawfile int_key "$in/intermediate-key" \
          '{ "step-ca": { data: { "ca.crt": $ca_crt, "ca.key": $ca_key, "intermediate.key": $int_key }, condition: "isDefaultBranch" } }' \
          > "$out/value"
      '';
    };
  };
}
