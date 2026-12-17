{
  writeShellApplication,
  iets,
  step-cli,
  openssl,
}:
# Builds in the store of eve, see machines/eve/modules/nix-grpc-store.nix.
writeShellApplication {
  name = "eve-build";
  runtimeInputs = [
    iets
    step-cli
    openssl
  ];
  text = ''
    dir="''${XDG_DATA_HOME:-$HOME/.local/share}/nix-grpc-store"
    crt="$dir/client.crt" key="$dir/client.key"

    if ! openssl x509 -in "$crt" -noout -checkend 3600 >/dev/null 2>&1; then
      mkdir -p "$dir"
      # step wants the address of the account that logs in at Authelia.
      if [[ ! -s "$dir/email" ]]; then
        read -r -p "eve-build: email of your account at auth.thalheim.io: " email
        echo "$email" > "$dir/email"
      fi
      step ca certificate "$(< "$dir/email")" "$crt" "$key" \
        --ca-url https://ca.r --root ${../../machines/eve/modules/step-ca/ca.crt} \
        --provisioner authelia --not-after 168h --force >&2
    fi

    exec iets build --builder "grpc://eve.thalheim.io:50051?client-cert=$crt&client-key=$key" "$@"
  '';
}
