# OpenAI-compatible gateway in front of our Qwen deployments. jack
# (self-hosted vLLM) is the primary backend; p0 is only used when jack
# fails. Clients see a single model name and one key.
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
    host = "::";
    inherit port;
    environmentFile = config.services.bunker-creds.files.litellm-env.path;
    settings = {
      model_list = [
        {
          model_name = model;
          litellm_params = {
            model = "hosted_vllm/qwen";
            api_base = "http://jack.r:8000/v1";
            api_key = "dummy";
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

  # Only reachable from retiolum (and locally, e.g. the hermes container).
  networking.firewall.interfaces."tinc.retiolum".allowedTCPPorts = [ port ];
}
