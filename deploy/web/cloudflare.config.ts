import { defineConfig } from "cf/config";

export default defineConfig({
  worker: {
    name: "fairground-web",
    compatibilityDate: "2026-12-07",
    domains: ["fgr.lab.petersmith.dev"],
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
});
