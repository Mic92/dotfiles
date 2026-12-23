# OpenAI-compatible gateway in front of our Qwen deployments. The chair's
# LiteLLM (self-hosted vLLM on several GPUs) is the primary backend; p0 is
# only used when it fails. Clients see a single model name; hosts in retiolum need no key.
{ config, ... }:
let
  port = 4000;
  model = "qwen";
in
{

  services.bunker-creds.files.litellm-env = {
    credentials = [ "env@litellm" ];
    restartUnits = [ "litellm" ];
  };

  services.litellm = {
    enable = true;
    host = "::1";
    inherit port;
    environmentFile = config.services.bunker-creds.files.litellm-env.path;
    settings = {
      model_list = [
        {
          model_name = model;
          litellm_params = {
            model = "hosted_vllm/qwen";
            api_base = "http://litellm.r:4000/v1";
            api_key = "os.environ/DSE_API_KEY";
          };
        }
        {
          model_name = "${model}-p0";
          litellm_params = {
            model = "hosted_vllm/Qwen3.8-27B-FP8";
            api_base = "https://inference.p0.contact/v1";
            api_key = "os.environ/P0_API_KEY";
          };
        }
      ];
      router_settings = {
        fallbacks = [ { ${model} = [ "${model}-p0" ]; } ];
        num_retries = 1;
        # Skip a dead backend for a while instead of timing out on every request.
        allowed_fails = 1;
        cooldown_time = 60;
      };
      litellm_settings = {
        drop_params = true;
        request_timeout = 600;
      };
      general_settings.master_key = "os.environ/LITELLM_MASTER_KEY";
    };
  };

  services.bunker-creds.files.litellm-nginx-auth = {
    credentials = [ "master-key@litellm" ];
    content = ''
      printf 'proxy_set_header Authorization "Bearer %s";\n' "$(cat "$CREDENTIALS_DIRECTORY/master-key@litellm")"
    '';
    owner = "nginx";
    restartUnits = [ "nginx" ];
  };

  # Hosts in retiolum use the gateway without a key: nginx adds ours, and
  # only for inference, so the management API stays closed.
  services.nginx.virtualHosts."ai.r" = {
    listen = [
      {
        addr = "[42:0:3c46:70c7:8526:2adf:7451:8bbb]";
        inherit port;
      }
    ];
    locations."~ ^/v1/(chat/completions|completions|models)$" = {
      proxyPass = "http://[::1]:${toString port}";
      extraConfig = ''
        include ${config.services.bunker-creds.files.litellm-nginx-auth.path};
        proxy_buffering off;
        proxy_read_timeout 600s;
        client_max_body_size 100m;
      '';
    };
    locations."/".return = "404";
  };
  networking.firewall.interfaces."tinc.retiolum".allowedTCPPorts = [ port ];
}
