# Deploying shinytigeR

How the app gets onto the server, what changed compared with the old version,
how to test it locally first, and what's still open. Hand-maintained (unlike
`README.md` and `Dockerfile` next to it, which `build.R` regenerates).

## Who does what

The app runs on the university's ShinyProxy server. We only have **SFTP
access** (no shell). The **server builds the Docker image itself** once an
empty `rebuild.txt` appears in `deploy-sd/`, and ShinyProxy starts one
container per student session.

| Step | Who |
|---|---|
| Build the upload folder (`rv run deploy/build.R`) | us, locally |
| Prepare and check the DB folder | us, locally |
| Upload both folders | us, SFTP |
| Start the build: an empty `rebuild.txt` in `deploy-sd/` | us, SFTP |
| `docker build -t shinytiger .` on the server | the server, automatically |
| ShinyProxy config (`application.yml`) | admin, unchanged |

On the server (paths as seen via SFTP, home of the `beitner` account):

```
shinyapps/
├── shinytigeR/deploy-sd/   build folder: Dockerfile, tarball, rv.lock, ...
└── shinytigeR-DB/          DB folder, mounted into the container at /opt/shinyapp:
    ├── db_item.sqlite, db_user.sqlite, db_credentials.sqlite, db_ability.sqlite
    ├── reg_code.txt
    ├── ai_config.json      AI feedback: on/off, models, cooldown (read on every request)
    ├── ai_system_prompt.txt AI feedback: the system prompt (not in the repo)
    ├── ai_lookup.csv       AI feedback: the source list (dev/export_ai_lookup.R)
    ├── db_ai_feedback.sqlite    AI feedback: created by the app on first use
    ├── db_item_feedback.sqlite  problems reported on single items: created by the app on first use
    └── img_item/           the item images (since Nov 2026, before: in the package)
```

Locally, the upload folder mirrors that, outside the repo, next to it:

```
app/
├── shinytigeR/             the repo (deploy/: build.R and this file)
└── upload/
    ├── deploy-sd/          → shinyapps/shinytigeR/deploy-sd/   written by rv run deploy/build.R
    └── shinytigeR-DB/      → shinyapps/shinytigeR-DB/          prepared by hand, step 2
```

Outside the repo because `upload/shinytigeR-DB/` holds the API key, and the
build output doesn't belong in git (until Dec 2026 `build.R` wrote into
`deploy/`).

Locally the same layout: the repo in `app/shinytigeR/`, the DB folder next to
it in `app/db/` (`dev/run.R` sets `TIGER_DB_DIR=../db`, as the image sets
`/opt/shinyapp`). So a local run finds its files exactly as the server does,
and a backup downloaded from the server can be used directly
(`TIGER_DB_DIR=<backup> rv run dev/run.R`).

## What changed compared with the old version

| | Old (2023/24) | New |
|---|---|---|
| Images | two: `shinytiger:base` (packages) + app image on top | one Dockerfile |
| R | `Dockerfile_base` said 4.5.2, the server actually ran **4.3.0** (base never rebuilt) | 4.6.1 (`rocker/r-ver:4.6.1`, Ubuntu 24.04) |
| R packages | `renv::restore()`, then `remotes::install_local()` compiled ~14 newer packages from CRAN at build time, **unpinned** | `rv sync --locked`: exactly the versions in `rv.lock`, prebuilt binaries from Posit Package Manager, nothing compiled |
| Package caching | separate base image (went stale unnoticed) | Docker layer cache: the package layer is reused until `rv.lock` changes, so an app update rebuilds in seconds. **Requires building without `--no-cache`** |
| sass/bslib cache | workarounds: `chmod o+x /root`, `sass.cache=FALSE` in `CMD` | `R_USER_CACHE_DIR=/tmp/R-cache`, `HOME=/tmp` |
| User, volume, port | admin's block | **the admin's block, verbatim** (`chmod o+x /root; addgroup ...; adduser ... --no-create-home ...`, `VOLUME`, `WORKDIR /opt/shinyapp`, `EXPOSE 3838`, `USER beitner`) |
| Time zone | UTC | `TZ=Europe/Berlin` (calendar, "zuletzt geübt", retry time-out use the local day) |
| Fonts | – | Fira Sans/Mono bundled in the app, no request to Google |
| `CMD` | `options(port, host, fullstacktrace, sass.cache ...); getwd(); sass::sass_cache_get(); library(shinytigeR); run_app()` | `options(shiny.port = 3838, shiny.host = '0.0.0.0'); shinytigeR::run_app()`. Same port and host; the rest was debugging and cache workarounds |
| DB folder | `db_item`, `db_user`, `db_credentials` | the same plus `db_ability.sqlite`, `reg_code.txt` and `img_item/` |
| Item images | in the package (`inst/app/www/img_item`), so new items needed a new build | in the DB folder (`img_item/`), uploaded together with `db_item.sqlite`, no build |
| Semester code | – | env var `TIGER_REG_CODE`, else `reg_code.txt` in the DB folder |

Unchanged for ShinyProxy: image name `shinytiger`, port 3838, uid 1002 / gid
1003, DB folder mounted at `/opt/shinyapp`. So the admin's ShinyProxy config
shouldn't need any change.

## Will it work on the server?

**Tested locally** (Docker Desktop, `linux/amd64` emulated, with a copy of the
server's data in the DB folder):

- the image builds from the build folder alone (about 5 minutes from scratch, 15 s
  after an app change);
- the container starts as uid 1002 without a home directory, no warnings in
  the log;
- login with the real `db_credentials.sqlite` format, an old 2023/24 user
  table is read completely (all 372 old tables checked), the ability estimate
  is written to `db_ability.sqlite`, answers are written to `db_user.sqlite`;
- semester code read from `reg_code.txt`, fonts served by the app.

**Not testable locally**, so these are the risks on the server:

1. **Internet access during the build.** The build downloads from
   `docker.io` (base image), `archive.ubuntu.com` (system packages),
   `github.com` (the `rv` binary) and `packagemanager.posit.co` (R packages).
   The old build already reached Posit Package Manager and Docker Hub;
   **`github.com` is new.** If it's blocked, the build fails at the `rv` step
   (fallback: put the rv binary into the upload folder and `COPY` it).
2. **Write access to the DB folder.** On a Linux server, uid 1002 must be able
   to write the **folder itself**, not just the files: SQLite (WAL mode)
   creates `db_*.sqlite-wal` / `-shm` files next to the databases. Docker
   Desktop on a Mac ignores these permissions, so the local test doesn't
   cover this. If the files belong to the `beitner` SFTP account (uid 1002),
   it's fine.
3. **CPU architecture.** The image is built for `linux/amd64`; the old build
   log shows `x86_64`, so this matches.
4. **ShinyProxy config.** We don't have `application.yml`. As long as the
   admin's config still points to the image `shinytiger` and mounts
   `shinytigeR-DB` at `/opt/shinyapp`, nothing changes.
5. **The whole folder must be mounted, not single files,** or `img_item/`
   won't be visible in the container (the items then show no images). Very
   likely already the case: the old app wrote 33,787 answers, and SQLite's
   journal file next to `db_user.sqlite` needs a writable folder in the
   container, which a single-file mount wouldn't give. Still, confirm with the
   admin.

## Steps for a release

### 1. Build the upload folder (locally)

```bash
rv run deploy/build.R
```

Writes `../upload/deploy-sd/`: the `Dockerfile`, a `README.md`, the tarball
`shinytigeR_<version>.tar.gz`, and copies of `rv.lock` / `rproject.toml`
(another folder: `rv run deploy/build.R <folder>`; never one inside the repo,
it refuses). Only these files are replaced. Run the test suite first.

### 2. Prepare the DB folder (locally)

First make sure there's a **fresh backup** of the server's `shinytigeR-DB/`
(today's snapshot of the daily backup in `data/server_db/`, or download the
folder with any `-wal`/`-shm` files) and keep it untouched.

Then put **only what goes onto the server** into `../upload/shinytigeR-DB/`:

- **`db_item.sqlite`** and **`img_item/`**, if the item pool changes: the pool
  that goes live and its images, built with `make` in `item_database/`
  (`release/`, see that folder's README; `make` already runs the items-only
  check below).
- **`reg_code.txt`**, if the semester code changes: the code on the first line.
- **AI feedback** (optional; without `ai_config.json` the feature is simply off):
  - `ai_config.json`: from `dev/ai_config.example.json`. `"enabled": false`
    switches it off at once, without a build. Missing or unreadable file = off.
  - `ai_system_prompt.txt`: the system prompt (German). Kept out of the public
    repo, so keep your own copy (e.g. with the kiwi project). It can be
    changed by SFTP like the config; every feedback stores which version it
    used, and the version's full text.
  - `ai_lookup.csv`: `Rscript dev/export_ai_lookup.R <lookup.xlsx> <folder>`
    (exports the Excel list and refuses if it has problems). The list isn't in
    the repo because the repo is public.
  - The API key: `llm_key.txt` (the key on the first line) in the DB folder
    (decided with the admin, Dec 2026, see question 5). Readable only by
    uid 1002 (`-rw-------`, set after the upload, step 3), and left out of
    every copy of the folder you download (the daily backup script only
    fetches the databases). Changing the key: replace the file, no build or
    restart needed, the app reads it on every request.
- **Never** `db_user.sqlite`, `db_credentials.sqlite`, `db_ability.sqlite`,
  `db_ai_feedback.sqlite` or `db_item_feedback.sqlite`: the app writes them,
  and on the server they hold the students' data. They need no migration: old
  user tables are read as they are, missing columns are added on the next
  write. (`db_item_feedback.sqlite`, the problems students report on single
  items: read it with `rv run dev/item_feedback_report.R <downloaded folder>`.)

Check the folder (read-only):

```bash
rv run dev/check_deploy_dbs.R --upload
```

(`--upload` checks `../upload/shinytigeR-DB/`: it fails if one of the
databases above is in it, and doesn't need them. Without `--upload` it checks
a complete DB folder, e.g. `../db` or a downloaded backup.) It must end with
"Ready to upload". It also lists items without `irt_diff`
(they don't count towards the ability estimate). For the AI feedback it checks
`ai_config.json` (readable, models listed, no unknown keys such as the old
`cooldown_hours`, and no cooldown of 0, the local testing value),
`ai_system_prompt.txt` (present, and mentioning the placeholders, blocks and
fields the code relies on) and `ai_lookup.csv`, and says where the key comes
from. Without `ai_config.json`
it only notes that the feature is off.

### 3. Upload (SFTP)

- Build folder: rename the old `shinyapps/shinytigeR/deploy-sd/` first (e.g.
  `deploy-sd.old`) to keep it, then upload `../upload/deploy-sd/` as
  `shinyapps/shinytigeR/deploy-sd/`.
- DB folder: copy the **contents** of `../upload/shinytigeR-DB/` into
  `shinyapps/shinytigeR-DB/` (replacing files of the same name). **Copy, don't
  synchronise or mirror** in WinSCP: a sync deletes files on the server that
  aren't in the upload folder, and that's every database with the students'
  data.
- Then set `llm_key.txt` to owner-only and check it (WinSCP: file
  properties, permissions 0600; or `sftp`):
  ```
  sftp> chmod 600 llm_key.txt
  sftp> ls -l llm_key.txt
  -rw-------    ? 1002     1003    ...   llm_key.txt
  ```
  Your SFTP login is the app's user (uid 1002), so the app can still read it.
  New items later: upload `db_item.sqlite` and their images in `img_item/`,
  no new build needed.

### 4. Start the build

Upload an **empty `rebuild.txt` into `deploy-sd/`**, as the **last** file,
after the build folder and the DB folder are complete (so the build doesn't
start on a half-uploaded folder). The server then builds the image
(`docker build -t shinytiger .` in `deploy-sd/`), **deletes `rebuild.txt`**
once it has picked it up, and writes a **log file there while it builds**;
refresh the folder in WinSCP to follow it, and look for errors at its end.
For another build, upload a new empty `rebuild.txt`.

No email to the admin needed. The packages sit in a cached Docker layer that
is reused until `rv.lock` changes, so an app update builds in seconds; a new
`rv.lock` takes a few minutes.

### 5. Check on the server

- Open the app, log in (an existing account), open "Fortschritt".
- Answer one item, check that it shows up on the dashboard.
- Register a test account with the semester code.
- Via SFTP: `db_ability.sqlite` has grown, `db_user.sqlite-wal` may appear.

For later app updates only steps 1, 3 (build folder) and 4 are needed; the DB
folder stays as it is. New or changed items: upload `db_item.sqlite` and
their images in `img_item/`, no build needed.

## Which URL to hand out

**<https://tiger.uni-frankfurt.de/app_direct/shinytigeR/>** (with the
trailing slash, otherwise the app's relative CSS/JS/image paths can break).

ShinyProxy serves every app under two routes:

- `/app/shinytigeR` is ShinyProxy's own wrapper page (navbar, loading screen,
  heartbeats, reconnect dialog) with the app in an iframe. The server runs an
  older ShinyProxy 2.x whose template has **no viewport meta tag**, so phones
  lay that page out ~980 px wide, the iframe gets the same width, and none of
  the app's narrow-screen media/container queries ever match: on a phone it
  looks like the laptop layout, scaled down. The app's own viewport tag
  (added by bslib) doesn't help, browsers ignore it inside an iframe.
  Checked Nov 2026.
- `/app_direct/shinytigeR/` sends the browser straight to the container, so
  the app is the top-level page and its viewport tag works. Confirmed on a
  phone: the layout adapts.

Nothing in tigeR needs the wrapper (login, logout, registration are in the
app). Differences on the direct route: no loading screen (a cold start is a
few seconds of blank page), Shiny's grey "disconnected" screen instead of
ShinyProxy's reconnect dialog (a reload fixes both), and the wrapper's
heartbeats are missing, so check once that an idle session (10–15 min)
isn't cut off; if it is, the admin can raise `heartbeat-timeout`.

The proper fix is on the admin's side (question 6 below); until then use
the direct link everywhere (Moodle, slides, emails).

## Testing locally

Needs Docker Desktop and about 4 GB of free disk. **Don't let the disk run
full during a build**: that left truncated (0-byte) files in Docker's image
layers once, which Docker then kept reusing. Fix:
`docker rmi -f rocker/r-ver:4.6.1 && docker builder prune -af`, then build
again.

```bash
rv run deploy/build.R
docker build --platform linux/amd64 -t shinytiger:test ../upload/deploy-sd
```

Prepare a test DB folder **with copies** (never the server backup itself), as
in step 2, then run it like ShinyProxy does:

```bash
docker run --rm --platform linux/amd64 -p 7333:3838 \
  -v <test folder>:/opt/shinyapp shinytiger:test
```

Wait for `Listening on http://0.0.0.0:3838` (slow under emulation on Apple
Silicon), then open <http://localhost:7333>. Stop with Ctrl+C. The log should
show no warnings apart from the two "replacing previous import" lines.

Useful checks inside the running container (`docker ps` for its name):

```bash
docker exec <name> sh -c 'id; echo $TZ $HOME; ls -la /opt/shinyapp'
```

## Questions for the admin

1. Which parts of the old Dockerfile are required? Is the `CMD` one of them
   (ours keeps port and host, drops the debugging/cache options)?
2. Can the build reach `github.com` (new: the `rv` download) and
   `cran.r-project.org` (ellmer 0.4.1 and httr2 1.2.2 come from the CRAN
   archive, pinned in `rproject.toml` so rlang and ~30 other packages stay at
   their locked versions)?
3. Can uid 1002 write the DB folder itself (SQLite's `-wal`/`-shm` files)?
4. Optional: can `TIGER_REG_CODE` be set as `container-env` in ShinyProxy?
   (Otherwise `reg_code.txt` is used.)
5. For the AI feedback: can the **running** container reach
   `litellm.s.studiumdigitale.uni-frankfurt.de` (HTTPS), and where does the
   API key go? **Answered Dec 2026:** LiteLLM is reachable; the key goes in
   `llm_key.txt` in the DB folder, uploaded by us with `-rw-------`, no admin
   step needed (not as `container-env`).
6. Can the ShinyProxy template get a viewport tag in its `<head>`
   (`app.html`, or the template under `proxy.template-path`)?
   `<meta name="viewport" content="width=device-width, initial-scale=1">`.
   Without it the app doesn't adapt on phones under `/app/shinytigeR`
   (see "Which URL to hand out"). Updating to ShinyProxy 3.x would also fix
   it; alternatively redirect `/app/shinytigeR` to the `app_direct` URL.

## Troubleshooting

| Symptom | Cause / fix |
|---|---|
| `object 'app_server' not found` at startup | `inst/app/app.R` must call `shinytigeR::app_ui()` / `shinytigeR::app_server` (the `CMD` doesn't attach the package) |
| `rv sync` fails on `cran.r-project.org/__linux__/...` | the CRAN entry in `rproject.toml` needs `force_source = true` (rv looks for Linux binaries in every repository; only PPM has them) |
| `Could not find an R version matching 4.6` | corrupted base image (see disk-full note above); remove it and rebuild |
| Practice view shows no answer options, "Antwort prüfen" never enables | `db_item.sqlite` in an old format (`answer_mode` missing): build the pool again with `make` in `item_database/`, check with `check_deploy_dbs.R` |
| "Persönliches Feedback" says "zurzeit nicht verfügbar" | `ai_config.json` missing, unreadable or `"enabled": false`, or no key (`TIGER_LLM_KEY` unset and no `llm_key.txt`) |
| "Persönliches Feedback" says "gerade nicht verfügbar" | every model failed: look at the `api_call` table in `db_ai_feedback.sqlite` (`outcome`, `message`). All `connection`: the container can't reach the API (question 5); `unavailable` with 401: wrong key; 404: the model was removed from the API, change `models` in `ai_config.json` |
| Registration says "derzeit nicht verfügbar" | no semester code: `reg_code.txt` missing/empty and `TIGER_REG_CODE` unset |
| Old student sees an empty dashboard | shouldn't happen any more (`db_get_userdata()` handles old tables without `skipped`); check that the build includes that fix |
| Phone shows the laptop layout, scaled down | opened via `/app/shinytigeR`: ShinyProxy's wrapper page has no viewport tag. Use `/app_direct/shinytigeR/` (see "Which URL to hand out"), admin question 6 |
