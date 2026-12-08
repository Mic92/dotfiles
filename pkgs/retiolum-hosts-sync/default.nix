{ python3 }:

python3.pkgs.buildPythonApplication {
  pname = "retiolum-hosts-sync";
  version = "0.1.0";

  src = ./.;

  pyproject = true;

  build-system = [ python3.pkgs.hatchling ];

  nativeCheckInputs = [ python3.pkgs.pytestCheckHook ];

  meta = {
    description = "Keep a directory of tinc host files in line with a JSON file of them";
    mainProgram = "retiolum-hosts-sync";
  };
}
