import { Container, getContainer } from "@cloudflare/containers";

export class FairgroundContainer extends Container {
  defaultPort = 8080;
  sleepAfter = "10m";
  envVars = {
    FAIRGROUND_HOST: "0.0.0.0",
    FAIRGROUND_PORT: "8080",
    FAIRGROUND_SERVE_ASSETS: "false",
    FAIRGROUND_API_ORIGIN: "https://api.fgr.lab.petersmith.dev",
    FAIRGROUND_CORS_ORIGIN: "https://fgr.lab.petersmith.dev",
  };
}

interface Env {
  FAIRGROUND_API: DurableObjectNamespace<FairgroundContainer>;
}

export default {
  async fetch(request: Request, env: Env): Promise<Response> {
    const container = getContainer(env.FAIRGROUND_API, "default");
    return container.fetch(request);
  },
};
