# Docker deployment with Dokploy

The production image is built from `weapp2/Futmondo/Dockerfile`. The older
`weapp2/docker` directory describes a separate development container and has no
Dockerfile in this checkout.

## Dokploy application settings

Connect this repository and select branch `2.0` (or another branch containing
this Dockerfile). Configure both sections of the General tab, saving each:

- Provider Build Path: `/weapp2/Futmondo`.
- Build Type: Dockerfile.
- Dockerfile Path: `Dockerfile`.
- Docker Context Path: `.`.
- Docker Build Stage: leave empty.
- Replicas: start with one; scaling needs a separate session-routing review.

Dockerfile Path and Docker Context Path are relative to the Provider Build Path,
not always to the repository root. With the settings above, do not repeat
`weapp2/Futmondo` or use the old `weapp2/docker` directory in either field.
In the Environment tab, turn off **Create Environment File** (if offered), save,
and keep the application runtime environment variables configured there. This app
uses runtime variables and does not need a generated build-time `.env` file.

If cloning succeeds but deployment reports `cannot create .../.env: Directory
nonexistent`, the failure is before the Docker image build. A path such as
`code/weapp2/Futmondo/weapp2/docker/.env` indicates that the provider build directory
has been combined with a Dockerfile path for the old development directory.
Correct the paths above and redeploy; creating the missing nested directory would
leave the incorrect Dockerfile selection in place. Official examples use the
same subdirectory Build Path plus local Dockerfile convention:
https://docs.dokploy.com/docs/core/deno

In the application's Domains tab, set Host to your actual main domain (for example
`yourdomain.com`), Path to `/`, Container Port to `3838`, HTTPS enabled, and
certificate provider to Let's Encrypt. Leave Internal Path empty and Strip Path
disabled. Point the domain's DNS A record (`@` at most providers) to the Contabo
VM's public IPv4 address. DNS records contain no port or URL path. Ensure existing
AAAA records, if any, also lead to this server or remove obsolete records. Ports
80 and 443 must be reachable for the default HTTP/HTTPS configuration; do not
publish port 3838 separately. Configure the Dokploy panel on a separate hostname.

`shiny-server.conf` serves `/srv/shiny-server/futmondo` directly at `/` using
`app_dir`, so the app is available at `https://yourdomain.com/` with no `/myapp/`
prefix. Commit/push changes, then deploy. Domain settings for Dokploy Applications
are applied without a rebuild; Dockerfile or Shiny configuration changes require
a deployment.

## Configuration and persistence

Set the existing server-only environment variables from the README in Dokploy's
application Environment tab, including the database URL and server-role key.
Never use Docker build arguments, image layers, or repository files for secrets.
The image retains Rocker's `/init` startup, which makes runtime environment
variables available to Shiny's R processes. Keep remembered login disabled until
the HTTPS cookie flow has been checked on the deployed hostname; preserve the
same encryption key across deployments if the feature is enabled later.

The existing database remains the durable store for reusable API observations,
context, timestamps, and completeness metadata. Container memory and files are
not durable caches. This deployment does not migrate or reset the database,
install scheduled workers, or alter factual calculations. Apply any required
existing database migrations separately as documented in the README.

## Mobile reconnection: retain the live session for 30 minutes

The Docker build customizes Shiny Server's existing-session reconnect window to
1,800 seconds, with a matching 1,800,000 ms browser retry window. No environment
variable or database migration is needed. Redeploy the application in Dokploy to
build the updated image; restarting the old image does not install this change.
The deploy itself closes sessions running in the old container.

When switching tabs or locking a phone breaks its connection, Shiny Server keeps
the same R session for up to 30 minutes after detecting the disconnection. If the
same page reconnects within the window, its login, selections and reactive state
can continue. If the phone discards/reloads the page, the container restarts, the
R process fails, or the window expires, that live state is lost. Remembered login
is a separate feature for restoring access to a new session.

When Shiny Server displays its final disconnect message, LigaRadar shows a
modal with a radar beam sweeping across the fixed football pitch. The shared
`fm_pitch_radar(sweep = TRUE)` illustration rotates the beam every four seconds
while the modal is open and holds it still when reduced motion is enabled.
**Refresh page** turns amber when pressed, gives the browser 180 ms to show the feedback, then
reloads the current URL and can start a new session. The host's retry
countdown and **Try now** link remain available during automatic recovery. The
dialog closes if the connection becomes available again. Running directly with
Shiny also shows it on a socket close when Shiny has no reconnect notification.
The browser assets watch the host's reconnect message and listen for Shiny's
connection events. [Shiny Server reconnect UI](https://github.com/rstudio/shiny-server-client/blob/master/lib/reconnect-ui.js)

This is a narrowly guarded upstream-source customization, not an
`app_idle_timeout` change. That directive only keeps an R process with no
connections warm and does not extend a disconnected session. The build helper
`scripts/patch-shiny-reconnect.cjs` patches the installed server's robust-connection
constructor and browser options in `R/SockJSAdapter.R`. The build runs
`test/test_shiny_reconnect.cjs` against the installed upstream code and fails if
its expected source contracts change. Build helpers/tests are removed from their
temporary location before application files are copied into the image. Keep this
check when updating the Rocker image or Shiny Server. See Posit's
[existing-session reconnection explanation](https://shiny.posit.co/r/articles/improve/reconnecting/).

Retaining a disconnected session retains its in-memory data and existing reactive
work. Shiny Server buffers unacknowledged outputs until reconnect acknowledgement
or expiry; it has no built-in byte cap on that buffer. The existing one-second
round countdown can queue approximately 1,800 updates in this window, and existing
notification timers can continue. This adds no new polling schedule but can
increase total CPU, requests and memory compared with releasing a session after
15 seconds. Existing browser reconnect attempts also continue longer, using the
upstream retry backoff while the browser is awake. Monitor memory and concurrent
sessions on the VM, especially with multiple disconnected phones. Successful
reusable API observations still belong
in the existing durable database; reconnection memory is not a persistent cache.

## Build and verify

From the repository root:

```sh
docker build -f weapp2/Futmondo/Dockerfile -t futmondo:local weapp2/Futmondo
docker run --rm -p 127.0.0.1:3838:3838 futmondo:local
```

Open `http://127.0.0.1:3838/` to check the login page. Test deployment first with no
real account operations. In Dokploy, verify the public homepage, a Shiny WebSocket
connection, navigation after a private test login, and HTTPS before directing
normal users to the new deployment. Inspect application logs for missing packages
or startup errors; never publish private request payloads or credentials.

R is pinned to 4.6.1 to match the current manifest. Runtime packages are installed
from the base image's configured CRAN repository at build time; this is not an
exact restoration of every manifest package version. No application dependency
has been added. The `.dockerignore` allowlist excludes legacy projects, secrets,
HAR captures, source backups, internal documentation, and development files from
the deployed app. Only the named reconnect build helper and its focused test are
also permitted in the build context; they are not deployed application files.

Dependency installation precedes the code copy so normal source updates reuse
the dependency layer. Build concurrency defaults to two jobs; set `NCPUS=1` as a
non-secret build argument if the VM has limited RAM. The reconnection change adds
no new reactive timers or polling but extends the lifetime of existing session
work and buffered outputs, as described above. Actual image build cost, server
memory, concurrent-session behavior, and hosted cookie flow must be measured on
the target server.


## Opt-in Python acquisition service

The updated Docker image also installs pinned Python dependencies and starts `/etc/services.d/futmondo-worker` under the existing `/init` supervisor as the unprivileged `shiny` user. No extra port, cron or Dokploy application is required. Apply the additive worker migration before setting the separate runtime encryption key and enabling accounts. The service starts automatically but never enrolls a user without consent. See [configuration, sizing, lifecycle and rollback](python_worker.md). A full Docker build/start remains a required target-host check; local interpreter/protocol tests do not replace it.

## Automatic rollout

The owner confirmed on2026-11-13 that Dokploy automatically deploys this
application after a push. Use commit/push as the normal trigger and verify the
resulting deployment; do not routinely require a separate manual deploy. A
missing Docker connection in a development session does not disable Dokploy's
remote auto deployment. If a pushed revision does not become available, inspect
the automatic build/deployment result before choosing a recovery action.


## Player-card runtime fingerprint

Each Docker build writes `/player-card-runtime.json` into the app's existing
static web directory after copying source. It contains version 1, behavior
`target-only-selection` and SHA-256 fingerprints of the selected-player module,
championship-market join, Market/Today table projections and availability helper. The existing Python standard
library produces it at build time; no environment variable, package, service,
request loop or account information is involved. The marker is code-only public
metadata and is not an authenticated availability check.

Compare its five hashes against the deployed commit before attributing a hosted
report to that implementation. An older image has no marker; rebuilding is
required. This does not certify the private account flow or preserve an old
browser session across deployment. The release label in `release-info.json`
is static legacy metadata. Docker writes its `runtime_sha256["award_runtime.R"]`
entry from the copied R file during the build. Compare that entry with the
pushed file to verify the Round awards reader in the hosted image.


## Lineup departure runtime fingerprint

Docker builds also write `/lineup-departure-runtime.json`, version 1 with behavior `shared-departure-prerequisites` and SHA-256 hashes for `server.R` and `Modules/Players_in_Teams_Module.R`. Compare both hashes with the pushed commit to verify the zero-departure reader-handoff fix has reached the hosted image. The static marker contains code metadata only; the app does not poll it. Existing player-card fingerprint behavior is unchanged. No dependency, environment variable or database migration is needed. Public source fingerprint verification does not claim access to an authenticated user's browser session.

## Rehearsal PostgREST

Create a dedicated Docker Compose service from branch `2.0`, using repository-relative path `weapp2/Futmondo/deploy/rehearsal/compose.yaml`. Select Compose mode. Configure the settings listed in README on this service only. Use the existing attachable network shared with the PostgreSQL service. The gateway has a unique internal alias, no published host port and no public domain. Clients on that network use `http://ligaradar-rehearsal-rest:8080` as their base URL. Caddy forwards `/rest/v1/*` to the loopback PostgREST listener and returns 404 for other paths.

PostgREST connects exclusively to `ligaradar_rehearsal` with verified TLS. The `lr_rehearsal_authenticator` SQL login has NOINHERIT and membership in `lr_rehearsal_service_role`. Sign the rehearsal client JWT with that role claim and an expiry. Give clients only the signed token. The initial smoke token has a seven-day lifetime. The service uses rollback mode for synthetic write checks, a two-connection pool and no anonymous role.

For host verification, set `REHEARSAL_APP_IMAGE` to the already-built, locally available LigaRadar application image tag or ID on Contabo. Deploy the two default services. Once the endpoint is ready, use the same Compose project, configuration file and environment to run `docker compose --profile verify run --rm verify`. The check overrides the image entrypoint and runs the repository's Shiny and Python client tests against the private route. The tests use a synthetic preference and worker account. They require a populated real-club table and rollback mode. Dashboard/API access or a working host session is needed to deploy and run this check on Contabo.

### Hosted rehearsal service · 2026-12-08

The LigaRadar Dokploy project now contains a separate Compose service named **Rehearsal REST**. Its private base URL is `http://ligaradar-rehearsal-rest:8080` on `dokploy-network`. The deployed raw Compose configuration embeds the versioned Caddyfile, public CA and check scripts as Docker configs. Credentials are supplied through the rehearsal service environment. Its one-shot verifier waits for the private endpoint, runs both checks in the existing LigaRadar image and exits. An exited verifier with code zero is expected. The hosted rehearsal JWT has a seven-day lifetime from issuance. Refresh the signed rehearsal client token for later runs after expiry.

### Production REST gateway · 2026-12-08

The LigaRadar Dokploy project contains **Production REST**. The hosted raw configuration uses the [production stack](../deploy/production/compose.yaml) with the shared path-rewrite configuration and public PostgreSQL certificate embedded as Docker configs. Caddy publishes no host port. PostgREST listens on loopback in its network namespace, uses eight pooled connections, and limits responses to 1,000 rows. The application's existing image and supervised worker share the base URL `http://ligaradar-prod-rest:8080` and the production service JWT. Apply updated values through the application's Environment settings and reload the existing image. The rehearsal gateway is independently configured for rolled-back test writes.
