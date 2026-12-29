import { bindings, defineConfig, defineContainer, exports } from "cf/config";
import * as entrypoint from "./src/index.ts" with { type: "cf-worker" };

const fairgroundContainer = defineContainer({
  name: "fairground-api",
  image: { dockerfile: "../../Dockerfile" },
  instanceType: "basic",
  maxInstances: 1,
});

export default defineConfig({
  worker: {
    name: "fairground-api",
    entrypoint,
    compatibilityDate: "2026-12-07",
    domains: ["api.fgr.lab.petersmith.dev"],
    exports: {
      FairgroundContainer: exports.durableObject({
        storage: "sqlite",
        container: fairgroundContainer,
      }),
    },
    env: {
      FAIRGROUND_API: bindings.durableObject({
        worker: "fairground-api",
        exportName: "FairgroundContainer",
      }),
    },
    observability: {
      enabled: true,
      logs: {
        enabled: true,
      },
      traces: {
        enabled: true,
      },
    },
  },
  containers: [fairgroundContainer],
});
