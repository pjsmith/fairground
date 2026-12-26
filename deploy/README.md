# Deploying Fairground on Cloudflare

Fairground's browser reference implementation is split across two Cloudflare Workers:

| Component | Path | Domain | Runtime |
| --- | --- | --- | --- |
| Static frontend | `deploy/web` | `https://fgr.lab.petersmith.dev` | Workers Static Assets |
| Game API / HTMX backend | `deploy/api` | `https://api.fgr.lab.petersmith.dev` | Worker + Cloudflare Container (`basic`, 1 GiB RAM) |

Both hostnames are configured as **Workers Custom Domains**, so Cloudflare automatically manages DNS records and dedicated Advanced Certificates (including the 4th-level subdomain `api.fgr.lab.petersmith.dev`).

## Prerequisites

- A Cloudflare account on the **Workers Paid** plan (required for Containers) with the `petersmith.dev` zone.
- **Node.js ≥ 22.18** and the Cloudflare CLI (`npm install --global cf`, then `cf auth login`).
- **Docker** running locally for building/pushing the container image (or Cloudflare Workers Builds connected to Git for remote builds).

## Deploy

### Option 1: GitHub Actions (Recommended)

Add your Cloudflare API token as a GitHub Actions repository secret named `CLOUDFLARE_API_TOKEN` (Settings → Secrets and variables → Actions). The `.github/workflows/deploy.yml` workflow builds and dry-runs on PRs, and deploys both Workers automatically on pushes to `main` or manual `workflow_dispatch` runs.

### Option 2: Local CLI

1. **Deploy the API Container Worker first:**

   ```sh
   cd deploy/api
   npm install
   npm run deploy
   ```

   Wait for the first container provisioning to complete, then verify:

   ```sh
   curl -i https://api.fgr.lab.petersmith.dev/health
   ```

2. **Deploy the static web frontend Worker:**

   ```sh
   cd deploy/web
   npm install
   npm run deploy
   ```

   Open `https://fgr.lab.petersmith.dev` in your browser. The page loads from Cloudflare's edge and fetches the initial `#game-viewport` from `https://api.fgr.lab.petersmith.dev/game/state`.

## Notes

- **Ephemeral state:** Container disks are ephemeral and the container sleeps after 10 minutes of inactivity (`sleepAfter = "10m"`). In-memory game state and local `saves/*.edn` files reset on sleep or redeploy. Persistent Cloudflare-native saves (R2) are tracked in [issue #1](https://github.com/pjsmith/fairground/issues/1).
- **Observability:** Both Workers enable Workers Logs and Traces. Stream live logs with `cf observability tail --worker fairground-api`.
