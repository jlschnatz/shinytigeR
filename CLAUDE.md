# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

---

## What this project is

**shinytigeR** (Training mit individuell generierten Erfolgsrückmeldungen in R) is a Shiny web app for Goethe University psychology students to practice statistics and R. Students log in, filter and select multiple-choice practice items, answer them, receive immediate automated feedback, and track their progress via an IRT-based competency dashboard.

The app is structured as an **R package** (`shinytigeR`) with the Shiny app living in `inst/app/`. It is deployed via Docker on ShinyProxy.

---

## Commands

**For full local setup (installing R/`rv`/`libsodium`, or the Docker-based alternative), see `SETUP.md` — it's the authoritative onboarding doc.** The commands below assume that setup is already done.

```bash
# Run locally (from project root) — uses the rv-managed library, loads the
# package via pkgload::load_all(), starts at http://localhost:7331
rv run dev/run.R
```

```r

# or install the package first and call:
shinytigeR::run_app()

# Document (regenerate NAMESPACE and man/) — needs devtools or roxygen2,
# neither of which is in rproject.toml (see Testing below for why); install
# one separately (e.g. in a personal, non-rv-managed library) to run this
devtools::document()

# Check the package — same caveat as above
devtools::check(vignettes = FALSE)

# Build the server's build folder ../upload/deploy-sd/ (tarball + Dockerfile + README), see Deployment
rv run deploy/build.R
```

Note `docker/Dockerfile.dev` (used by `SETUP.md`'s Docker option) is dev-only (live source + package library, no production tarball) — distinct from the production `Dockerfile` that `deploy/build.R` generates (into `../upload/deploy-sd/`) for ShinyProxy, described under Deployment below.

### Manually testing numeric items

The full pool has real numeric items (`answer_mode = "num"`); the committed sample pool (`dev/db_item_sample.sqlite`, what a fresh clone gets via `dev/seed_db.R`) has four synthetic ones. Exercise the practice flow (typing an answer, matching/unmatched/skip, the check button) through the selector; "Spezifische Aufgabe auswählen" goes to `mod_inspect.R` instead.

The four sample items (all `type_item = "content"`; see "Numeric item rules" under Databases for what the columns mean):

| `id_item` | Learning area | Question (abridged) | Option values (`answeroption_01`…) | Ranges | `answer_correct` |
|---|---|---|---|---|---|
| `90001` | Deskriptivstatistik | Mean of 2, 4, 6, 8 | `5` / `4.5` / `6` / `20` | none (exact) | `1` |
| `90002` | Wahrscheinlichkeit | P(two heads in two fair coin flips), as a decimal | `0.25` / `0.5` / `0.75` / `1` | none (exact) | `1` |
| `90003` | Regression | ŷ for x = 4 given y = 2x + 3 | `11` / `9` / `8` / `24` | none (exact) | `1` |
| `90004` | Deskriptivstatistik | Variance of 2, 4, 6, 8, two decimals | `6.67` / `5` / `20` / `2.58` / `2.24` | 01: 6.66–6.67, 04: 2.58–2.59, 05: 2.23–2.24; 02/03 exact | `1;2` |

Useful manual cases: exact match (`5` on 90001), comma decimal (`0,25` on 90002), exact-only near-miss (`5.01` on 90001 → unmatched), matched distractor (`4.5` on 90001 → incorrect + its feedback), in-range value (`6,66` on 90004 → correct), second correct option (`5` on 90004 → correct, different feedback), ranged distractor (`2.59` on 90004 → incorrect), unmatched (`7`), and the skip button. They're only in the sample pool, not in the real one: to try them, seed a separate folder with `TIGER_DB_DIR=<new folder> rv run dev/seed_db.R` and run the app on it with `TIGER_DB_DIR=<new folder> rv run dev/run.R`.

**Item DB format:** the pool is built outside this repo, in `item_database/` (next to `app/`): `make` there runs `tigertools::build_release()` on the item files (`items/*.md`), the calibrated difficulties (`difficulty/calibrated.csv`, from the Stan calibration in `item_database/calibration/`) and the provisional ones (`difficulty/provisional.csv`), writes `release/db_item.sqlite` + `img_item/`, runs `dev/check_deploy_dbs.R --items-only` on it, and `make install` copies it into `../db`. A calibrated difficulty wins (`irt_provisional = 0`); the pool records its inputs and the tigertools commit in a `build_info` table. The scripts that migrated older pools in place (`migrate_answer_mode.R`, `migrate_numeric_bounds.R`, `migrate_drop_mc_skip.R`) and the one that added the numeric samples to a full pool (`add_numeric_samples.R`) were removed in Nov 2026 (see git history); `dev/check_deploy_dbs.R` still detects an old format.

### Dependency management (rv)

Dependencies are managed with [`rv`](https://github.com/A2-ai/rv), a Rust-based R package manager. Config is in `rproject.toml`; the resolved lock is in `rv.lock`.

```bash
rv sync        # install/update packages to match rv.lock
rv add <pkg>   # add a package and update rv.lock
rv remove <pkg>
rv run dev/run.R                # run with the rv-managed library on PATH
```

Do **not** edit `rv.lock` by hand. The `rv/` directory is the local package library (arm64/macOS dev); it is gitignored and not part of the built package.

### Testing

`testthat`, `withr`, and `pkgload` are in `rproject.toml` (all three are already declared in `DESCRIPTION`'s `Suggests:`, and `pkgload` is what `dev/run.R` uses to load the package). `devtools` deliberately is **not** — a dry run showed it pulls in ~25 extra packages (`roxygen2`, `rmarkdown`, `tinytex`, `usethis`, `rcmdcheck`, `stringi`, `ragg`/`systemfonts`, the `gert`/`credentials` git stack, …) and would even force a different `rlang` version, which risks shifting versions the app itself depends on. `testthat` + `withr` + `pkgload` alone add only 14 light packages with no new system dependencies (`fs` is the only sysreqs hit, and it's already pulled in by `shiny`/`bslib`).

Run the suite via `rv run`, which uses the rv-managed library regardless of what (if anything) is in a personal R library:

```bash
rv run -e 'pkgload::load_all(quiet = TRUE); testthat::test_dir("tests/testthat")'
```

If you have `devtools` available separately (e.g. in a personal, non-rv-managed library — not through `rv run`), `devtools::test()` / `devtools::test_active_file()` work the same way and are more convenient for iterating on a single file.

`tests/testthat/` (1800+ lines) covers `irt.R`, `db.R`, `utils.R`, the dashboard helpers, registration (`db_register_user`/`db_username_exists`/`REG_*` constants), and module reactivity for `mod_selector`, `mod_practice` (both `mc` and `num` answer modes), `mod_inspect` (both answer modes), and `mod_dashboard` via `shiny::testServer()`. `test-server.R` is the one exception that tests `app_server` itself end-to-end (`shiny::testServer(app_server, {...})`) rather than a single module — reserve that pattern for bugs that specifically span the `server.R` wiring layer between modules, like the one documented in `R/mod_dashboard.R`'s "Bug, hit and fixed once" callout below.

**`tests/testthat/helper-modules.R`** has reusable fixtures for `testServer()`-based module tests — check here before writing ad hoc test setup:

- `make_data_item()` — minimal 6-row `mc` item `data.frame` (2 areas × content/coding/content, IRT params set, `answer_mode = "mc"`)
- `make_numeric_item(id_item, correct_value, distractors, lower, upper, answer_correct)` — single-row `num` item `data.frame`, option values in reused `answeroption_0X` columns; `lower`/`upper` are per-option bounds aligned with `c(correct_value, distractors)` (default NA = exact match), `answer_correct` defaults to `"1"` (pass e.g. `"1;2"` for multi-correct)
- `fake_credentials(user)` — a logged-in `credentials()` reactive
- `selector_cell_inputs(area_vals, type_vals, n_items, only_new)` — builds the `cell_i_j` input list `mod_selector_server` expects
- `make_user_db(user, item_ids, correct, areas)` — writes a temp SQLite user DB pre-populated with response rows, returns its path
- `make_ability_db(user, computed_at, theta, n_items, se = NULL)` — writes a temp SQLite ability DB pre-populated with one saved snapshot (one row per learning area), returns its path. Without `se` it mimics the old schema (no `se` column)

> **Testing the skip button in `testServer()`:** it's `mod_practice`'s own `input$skip` (not a child module's), so `session$setInputs(skip = 1L)` works as a test's first call. Its observer deliberately has no `ignoreInit = TRUE` — with `ignoreInit`, `testServer()`'s synchronous first flush would swallow a click sent as the very first `setInputs()`; the initial `0`/`NULL` is already ignored by `ignoreNULL`.

---

## Project structure

```
app_v3/
├── DESCRIPTION            # package metadata; Imports lists all R dependencies
├── NAMESPACE              # auto-generated by devtools::document() — do not edit
├── .Rbuildignore          # excludes rv/, deploy/, app.R, *.sqlite from tarball
├── rproject.toml          # rv dependency config (repositories + top-level deps)
├── rv.lock                # full resolved dependency tree (auto-generated by rv)
│
├── R/                     # Package R source — all functions exported or internal
│   ├── run_app.R          # run_app() — the intended entry point (NAMESPACE also exports app_server/app_ui, mainly for testing/advanced use)
│   ├── shinytigeR-package.R  # package-level imports + globalVariables()
│   ├── constants.R        # app-wide constants (see below)
│   ├── db.R               # all SQLite access functions
│   ├── irt.R              # IRT model (1PL/Rasch) functions
│   ├── utils.R            # markdown/math rendering + answer helpers
│   ├── ui.R               # app_ui() — top-level page_navbar layout
│   ├── server.R           # app_server() — wires auth + all modules
│   ├── mod_home.R         # module: home/landing panel (post-login)
│   ├── mod_register.R     # module: self-registration (pre-login, semester-code gated)
│   ├── mod_selector.R     # module: item filter/selection UI
│   ├── mod_practice.R     # module: item display + answer checking; dispatches to mod_mc_answer/mod_numeric_answer
│   ├── mod_mc_answer.R    # module: MC answer widget (radios) — child of mod_practice.R
│   ├── mod_numeric_answer.R  # module: numeric answer widget (typed value, per-option range match) — child of mod_practice.R
│   ├── mod_inspect.R      # module: read-only item overview (direct ID lookup)
│   ├── mod_dashboard.R    # module: progress dashboard
│   ├── mod_faq.R          # module: FAQ tab (static UI: contact line, questions from faq.R)
│   ├── faq.R              # FAQ entries as data: faq_entries(), FAQ_TOPICS, faq_section()
│   ├── ai_feedback.R      # AI feedback ("Persönliches Feedback"): config, prompt, async model calls, db_ai_feedback.sqlite
│   ├── ai_feedback_card.R # the dashboard's "Persönliches Feedback" card (pure function of a view; server part in mod_dashboard.R)
│   ├── item_report.R      # "Problem melden" in practice: the form, db_item_feedback.sqlite
│   ├── exam_literature.R  # dashboard: "Zum Nacharbeiten" (exam literature for the weakest area), rank_weak_areas()
│   ├── legal.R            # Impressum & Datenschutz page (legal_sections(), legal_page()) + the footer (app_footer())
│   └── dashboard_details.R  # dashboard's bottom sections: "Lernstand im Detail" + "Lernverhalten" (pure helpers, no module)
│
├── dev/                     # README.md: which script is needed when
│   ├── run.R                    # local dev entrypoint — rv run dev/run.R
│   ├── seed_db.R                 # creates db_credentials.sqlite + empty db_user.sqlite; copies db_item_sample.sqlite in if db_item.sqlite is missing
│   ├── export_ai_lookup.R        # AI feedback's source list: Excel -> ai_lookup.csv in the DB folder (needs readxl, plain Rscript)
│   ├── try_ai_feedback.R         # generates AI feedback for a local user and prints it with the API calls' metadata
│   ├── ai_feedback_report.R      # read-only report on db_ai_feedback.sqlite: ratings per model/prompt, API errors, reasons, comments, sources to check
│   ├── item_feedback_report.R    # read-only report on db_item_feedback.sqlite: items reported most, reasons, comments
│   ├── ai_config.example.json    # template for ai_config.json in the DB folder
│   ├── check_deploy_dbs.R        # read-only check of a DB folder before upload (current format? sample items? images? files present?)
│   ├── db_item_sample.sqlite     # committed sample pool (18 items: 14 mc + 4 num)
│   └── img_item_sample/          # the sample items' images; seed_db.R copies them to <DB folder>/img_item
│
├── inst/extdata/
│   └── lookup_exam.csv    # exam literature per learning area (textbook sections, pandaR links), see R/exam_literature.R
│
├── inst/app/
│   ├── app.R              # loaded by runApp(); skips library() if already loaded via load_all()
│   └── www/
│       ├── css/app.css    # all custom CSS
│       ├── js/            # page scripts: practice.js, dashboard.js, tooltips.js (linked in ui.R)
│       ├── katex/         # KaTeX stylesheet + fonts (formulas are rendered in R, render_math())
│       └── logo/          # app branding: tiger_logo.svg (Goethe blue), tiger_logo_white.svg (navbar, login card), favicon.png (180 px, from the SVG)
│
├── deploy/
│   ├── build.R            # writes the server's build folder (Dockerfile, tarball, rv.lock, ...) to ../upload/deploy-sd/, outside the repo
│   └── DEPLOYMENT.md      # release steps, the upload folder, questions for the admin, troubleshooting
│
├── docker/                # dev-only Docker environment (not for deployment — see SETUP.md)
│   ├── Dockerfile.dev     # R 4.6 + rv + libsodium-dev; source is bind-mounted, not copied
│   ├── docker-compose.yml # bind-mounts project root; rv sync runs on container start
│   └── run_dev.R          # container entrypoint — like dev/run.R but binds 0.0.0.0, no browser launch
│
├── SETUP.md               # local setup guide: native (rig + rv) or Docker
│
├── tests/testthat/        # testthat suite — see "Testing" above
│
├── docs/                  # gitignored — forward-looking research memos, not shipped code docs
│                           # (dashboard/IRT redesign literature reviews, model comparisons)
│
```

**The DB folder is not in the repo, it sits next to it** (`app/db/`, `TIGER_DB_DIR`, default `../db`), laid out like the server's `shinytigeR-DB/` (mounted at `/opt/shinyapp`):

```
app/
├── shinytigeR/            # this repo
└── db/
    ├── db_item.sqlite         # item pool
    ├── db_user.sqlite         # per-user response log
    ├── db_ability.sqlite      # persisted per-user ability (theta) snapshots
    ├── db_credentials.sqlite  # hashed passwords
    ├── reg_code.txt           # semester code (optional locally)
    ├── db_ai_feedback.sqlite    # AI feedback: feedbacks, every API call, ratings (created on first use; db_feedback.sqlite until Dec 2026)
    ├── db_item_feedback.sqlite  # problems students reported on single items (created on first use)
    ├── ai_config.json         # AI feedback: on/off, models, cooldown, daily limit (optional; missing = off)
    ├── ai_system_prompt.txt   # AI feedback: the system prompt (German; not in the repo, it's public). Missing = feature off
    ├── ai_lookup.csv          # AI feedback: source list (dev/export_ai_lookup.R; not in the repo, it's public)
    ├── llm_key.txt            # AI feedback: API key, only if TIGER_LLM_KEY isn't set (also on the server, -rw-------)
    └── img_item/              # item images; paths baked into db_item.sqlite, don't rename without migrating
```

Until Nov 2026 the databases lived in the repo root and the images in the package (`inst/app/www/img_item`): new items then needed a new build, and items and images could get out of sync on the server.

---

## Architecture

### Module flow

The app has five Shiny modules wired together in `server.R`:

```mermaid
%%{init: {'theme': 'base', 'themeVariables': {'primaryColor': '#e8f0f7', 'primaryBorderColor': '#285f8a', 'primaryTextColor': '#1a1a1a', 'lineColor': '#285f8a', 'edgeLabelBackground': '#ffffff', 'clusterBkg': '#f8f9fa', 'clusterBorder': '#dee2e6'}}}%%
flowchart LR
    auth([Login]) --> home
    reg[mod_register\nself-registration] -.->|session reload| auth

    subgraph server.R
        home[mod_home\nlanding]
        sel[mod_selector\nfilter / pick]
        prac[mod_practice\ndisplay + check]
        insp[mod_inspect\nread-only overview]
        dash[mod_dashboard\nprogress]
    end

    home -->|go_train| sel
    sel  -->|practice_ids| prac
    sel  -->|inspect_id| insp
    prac -->|write_trigger| dash
    prac -->|practice_ids = NULL| sel
    insp -->|inspect_id = NULL| sel
```

- **`go_train`** is a plain callback function passed to `mod_home`. When the "Jetzt üben" button is clicked it calls `bslib::nav_select()` using the app-level session (captured in `server.R` via closure) to navigate to the train panel.
- **`practice_ids`** (`reactiveVal(NULL)`) drives the selector ↔ practice toggle. `NULL` means show the selector; an integer vector of item IDs means show the practice module. It lives in `server.R` and is passed by reference to both `mod_selector` and `mod_practice`.
- **`inspect_id`** (`reactiveVal(NULL)`) is set when a student looks up a single item by ID in the selector (see `R/mod_selector.R` below). It routes to `mod_inspect` — a read-only overview — instead of the practice queue, and takes priority over `practice_ids` in the train-view switch. It never triggers a DB write.
- **`write_trigger`** (`reactiveVal(0L)`) is incremented by `mod_practice` after every confirmed DB write. `mod_dashboard` uses it to invalidate its user-data cache without being directly coupled to the practice module. `mod_inspect` never touches it, since it never writes.
- **`dashboard_queue`** (`reactiveVal(NULL)`) says which kind of practice queue started on the dashboard is running: `"retry"` ("Fehler nochmal üben", `mod_dashboard_server`'s `retry_items` callback) or `"ai_feedback"` ("Aufgaben dazu üben" under an AI recommendation, its `practice_items` callback); `NULL` for a queue from the selector. Both callbacks go through `start_dashboard_queue()` (sets it, clears `inspect_id`, sets `practice_ids`, switches to the Üben tab). `mod_practice` stores those answers with that `practice_mode` and labels its back button „Zurück zum Fortschritt“; when the queue ends (finished or left), `server.R`'s view observer returns to the dashboard instead of the selector and clears it. (Until Nov 2026 a logical `retry_active`, for the retry queue only.)
- **`ability_computed_this_session`** (`reactiveVal(FALSE)`) latches `TRUE` once a fresh ability (θ) estimate has been computed and persisted to `db_ability.sqlite` during the current login — either by the silent auto-check that runs once right after login, or by `mod_dashboard`'s refresh button. It's declared in `server.R` alongside `write_trigger` and passed to `mod_dashboard_server`; see `R/mod_dashboard.R` below for why it exists (θ shouldn't be recomputed more than once per sitting).

### Authentication pattern

All modules are registered **inside** an `observeEvent(credentials()$user_auth, {...})` block in `server.R`. This means modules only activate after a successful login. Navbar tabs for protected panels (Üben, Fortschritt) are hidden via CSS on startup and revealed with `shinyjs::show()` post-login. The **FAQ tab is public**: it's static UI with no server part (`mod_faq.R`), so it works before login too, where questions like the forgotten password or the stored data matter most.

`mod_register_server` is the one exception — it's registered **before** the auth gate (self-registration has to work for users who don't have credentials yet). Its UI (`mod_register_ui`) sits in the login panel alongside the login form; `input$show_register`/`input$show_login` toggle between them via `shinyjs::runjs()` in `server.R` (`toggle_login_register()`), not `bslib::nav_select()` — this is a same-panel show/hide, not a tab switch. See `R/mod_register.R` below.

### Train panel view switching

All three views (selector, practice, inspect) are mounted **once** at login inside a `bslib::navset_hidden(id = "train_nav")` and then only switched with `bslib::nav_select()` — never remounted. `inspect_id` takes priority — if a student has looked up an item by ID, that overview shows even if a practice queue also happens to be set:

```r
output$train_view <- renderUI(            # no reactive deps -> renders once
  bslib::navset_hidden(id = "train_nav", selected = "selector",
    nav_panel_hidden("selector", mod_selector_ui("selector_1", data_item)),
    nav_panel_hidden("practice", mod_practice_ui("practice_1")),
    nav_panel_hidden("inspect",  mod_inspect_ui("inspect_1"))))
outputOptions(output, "train_view", suspendWhenHidden = FALSE)

observe({
  view <- if (!is.null(inspect_id())) "inspect"
          else if (is.null(practice_ids())) "selector" else "practice"
  bslib::nav_select("train_nav", view)
})
```

It's a `renderUI` (not static in `app_ui`) only because `mod_selector_ui()` needs `data_item`. All three module **servers** are registered once at login time and remain active; only the visible panel changes.

> **Don't switch back to a `renderUI` that remounts views on `practice_ids()`/`inspect_id()`.** That was the old design and caused a race: the remount and the module servers' `shinyjs` show/hide observers are separate reactive contexts with no ordering between them, so show/hide messages for the first practice item could reach the browser before its HTML existed and be silently dropped. With permanently mounted views the target DOM always exists, and module `actionButton`s are never recreated (so no resend-`0` quirk, see `item_id_badge()`). Consequence: views keep their state across switches — a module must reset its own state when its queue/id changes (e.g. `mod_practice_server`'s `observeEvent(practice_ids(), …)` resetting `check`/`next_item`; `mod_numeric_answer_server` clearing its field on item change), it can't rely on fresh HTML.

### Answer-mode dispatch inside `mod_practice.R`

Items are answered one of two ways, controlled by `db_item.sqlite`'s `answer_mode` column (`"mc"` or `"num"`): a multiple-choice radio group, or a typed numeric value matched against per-option value ranges (see "Numeric item rules" under Databases). `mod_practice.R` doesn't render either directly — it composes two child modules, **`mod_mc_answer.R`** and **`mod_numeric_answer.R`**, following the same "register once, toggle visibility" pattern as the top-level modules above (see `R/mod_practice.R` below for why visibility, not remounting).

---

## Key files in detail

### `R/constants.R`

Single source of truth for:

| Constant | Type | Purpose |
|---|---|---|
| `LEARNING_AREA_LEVELS` | `character` vector | Canonical ordering of the 7 topic areas; used as factor levels throughout |
| `LEARNING_AREA_LABELS` | named `character` | Short display names → full DB values (e.g. `"Inferenz" = "Grundlagen der Inferenzstatistik"`) |
| `ITEM_TYPE_LABELS` | named `character` | `"Inhaltlich" = "content"`, `"R-Code" = "coding"` — these must match `type_item` values in `db_item.sqlite` |
| `PRIMARY_COLOR` | `character` | `"#006290"`, the logo's blue (`www/logo/tiger_logo.svg`); before Nov 2026 `#285f8a`. Used in the theme and as `--tiger-primary` in `app.css` (keep both in sync). Practically the same as `ANSWER_COLORS$correct` (`#00618f`) |
| `ANSWER_COLORS` | named list | Hex colors for correct/incorrect/skip states |
| `SKIP_FEEDBACK` | `character` | Feedback text after the skip button, MC and numeric alike (skipping isn't stored in the item DB) |
| `THETA_RANGE` | `numeric(2)` | `c(-3, 3)`: bounds of `estimate_theta()`, also the effective ends of `COMPETENCY_SCALE` when computing label certainty |
| `CERTAINTY_HIGH` / `CERTAINTY_MED` | `numeric` | 2/3 and 1/3: cutoffs mapping the label probability to 3/2/1 certainty dots (IPCC calibrated probability language) |
| `COMPETENCY_SCALE` | `data.frame` | θ interval → competency label + color for the dashboard's "Dein Lernstand" card — see `R/mod_dashboard.R` below |
| `ESTIMATE_INTERVAL_LEVEL` | `numeric` | 0.8: coverage of the interval line in "Dein Lernstand im Detail" (normal approximation around θ̂) |
| `RETRY_MAX_ITEMS` / `RETRY_MIN_DAYS` | `integer` | 10 and 1: "Offene Fehler" retry queue — at most 10 items per queue (drawn at random), and a mistake is only retryable once its latest answer is ≥ 1 calendar day old (time-out against redoing the same items within minutes). Random selector draws are unaffected |
| `TRAJECTORY_COLOR` | `character` | Line/marker color of the "Fähigkeitsverlauf" panels — a dark neutral that stays readable on every competency band |
| `TRAJECTORY_WINDOWS` | named `numeric` | Time windows of the "Fähigkeitsverlauf" switch: `Gesamt` = NA (whole history), `4 Wochen` = 28, `2 Wochen` = 14 days back from now. Names are the button labels, the first is the default |
| `DB_ITEMS()` / `DB_USERS()` / `DB_CREDS()` / `DB_ABILITY()` / `ITEM_IMG_DIR()` | functions | Return full paths to the four SQLite files and the item image folder; read `TIGER_DB_DIR` env var (default `DB_DIR_DEFAULT` = `"../db"`, also when set but empty) |
| `CONTACT_EMAIL` | `character` | Shown in error messages (e.g. registration unavailable) and on the home panel |
| `REG_USERNAME_PATTERN` / `REG_PW_MIN_LENGTH` / `REG_MAX_ATTEMPTS` / `REG_ATTEMPT_DELAY_S` | validation constants | Used by `mod_register.R` — see that section below |
| `REG_CODE_FILE` | `character` | `"reg_code.txt"`: semester-code file in the DB folder, used when `TIGER_REG_CODE` isn't set (`read_secret()`) |
| `AI_*`, `DB_AI_FEEDBACK()` | various | AI feedback, see `R/ai_feedback.R` below: file names in the DB folder (`AI_CONFIG_FILE`, `AI_LOOKUP_FILE`, `AI_KEY_FILE`, env var `AI_KEY_ENV` = `TIGER_LLM_KEY`), `AI_CONFIG_DEFAULTS`, focus topics/sources per topic, `AI_EVIDENCE_WORDS`, `AI_LOOKUP_COLUMNS` (area → source-list column), format rules, rate-limit/blocking rules; the rating's reason codes (`AI_REASONS_NEGATIVE`, `AI_REASONS_POSITIVE`, `AI_REPORT_REASONS`: names are stored, labels shown) and `AI_COMMENT_MAX_CHARS` (500) |

> **Important:** `ITEM_TYPE_LABELS` values (`"content"`, `"coding"`) must exactly match the `type_item` column in `db_item.sqlite`. If item types change in the DB, update this constant.

> **Registration requires a semester code**: the env var `TIGER_REG_CODE`, else the first line of `reg_code.txt` (`REG_CODE_FILE`) in the DB folder, read via `read_secret()` in `mod_register.R` — the shared code students must enter to self-register (see Deployment > ShinyProxy). Unset in local dev by default, so registration will show "derzeit nicht verfügbar" unless you export it or create the file (gitignored).

### `R/db.R`

All database access. Uses a simple open/close pattern (`db_with()`) — no connection pooling.

| Function | Description |
|---|---|
| `db_with(path, fn, wal=FALSE)` | Opens a DBI connection, runs `fn(con)`, closes on exit. Set `wal=TRUE` for write operations |
| `db_get_items()` | Reads the full item pool from `db_item.sqlite`. Rewrites image paths: `"www/foo.png"` → `"img_item/foo.png"` to match Shiny's resource paths |
| `db_get_userdata(user_id)` | Returns all response rows for a user, or an empty `data.frame` if none. Reads rows written before unmatched numeric answers counted as wrong (`bool_correct` NULL, not skipped, `typed_value` set) as wrong (`score_legacy_unmatched()`), so old and new answers are scored alike without migrating any table |
| `db_user_exists(user_id)` | Returns `TRUE` if the user has any recorded responses |
| `db_write_response(user_id, df)` | Appends one response row; creates the user table if it doesn't exist yet. If the table already exists but is missing columns present in `df` (e.g. `typed_value` on a table created before numeric items existed), it `ALTER TABLE ... ADD COLUMN`s them first — per-user tables are created lazily from whatever `build_response_row()` produced on that user's *first-ever* write, so old tables predate newer columns and this keeps a schema change from needing a one-off migration of every existing table |
| `db_get_ability(user_id)` | Returns all saved ability (θ) snapshot rows for a user from `db_ability.sqlite`, or an empty `data.frame` if none |
| `db_write_ability(user_id, df)` | Appends one batch of ability rows (one row per learning area, sharing a `computed_at`); creates the user table if it doesn't exist yet, and adds any columns missing from an older table (e.g. `se`) via `ALTER TABLE` |
| `ability_needs_update(user_id)` | `TRUE` if the user has an answer (skips don't count) newer than their most recently saved ability estimate (or has answers but no estimate yet); `FALSE` if there's nothing new, or no answers at all. Ignores skips like `compute_and_save_ability()` does, which writes nothing for them — counting them would leave this stuck at `TRUE` |
| `db_get_credentials()` | Returns the credentials table for `shinyauthr` |
| `db_username_exists(username)` | `TRUE`/`FALSE`; **ignores case** (`COLLATE NOCASE`), like `db_register_user()`'s check: per-user tables are named by username and SQLite table names ignore case, so `Anna` and `anna` would share one table and see each other's answers. Login stays case-sensitive. Used by `mod_register.R` |
| `db_register_user(username, password_plain)` | Inserts a new row into `credentials_db` inside a `BEGIN IMMEDIATE` transaction (dupe-check + insert are atomic); hashes with `sodium::password_store()`; `stop("username_taken")` if the username exists |

**DB path resolution:** All functions default to `DB_ITEMS()` / `DB_USERS()` / `DB_CREDS()` which read `TIGER_DB_DIR` from the environment. Locally `dev/run.R` sets it to `../db` (the folder next to the repo, absolute path). In Docker it is set to `/opt/shinyapp` (the mounted volume); the dev compose setup mounts `../db` at `/db`.

### `R/irt.R`

One-parameter logistic (1PL / Rasch) IRT model for estimating student ability. Switched from 2PL: every item is treated as equally discriminating (a = 1), so only the difficulty `irt_diff` is used and `irt_discr` is ignored (the column stays in `db_item.sqlite`).

| Function | Description |
|---|---|
| `irf_1pl(theta, b)` | Item response probability: `plogis(theta - b)` |
| `iteminfo_1pl(theta, b)` | Item information `P * (1 - P)` (max 0.25 at θ = b) |
| `estimate_theta(responses, a, b)` | MLE via L-BFGS-B (`optim`), bounded to `THETA_RANGE` (`[-3, 3]`). Returns `NA` on error |
| `sem_1pl(theta, b)` | Standard error of the estimate: `1 / sqrt(sum(iteminfo_1pl(θ̂, b)))` |
| `prob_in_interval(theta, se, lower, upper)` | P(true θ ∈ [lower, upper)) under the normal approximation N(θ̂, SE²); drives the dashboard's certainty dots |
| `estimate_competency(responses, items, areas)` | Runs `estimate_theta` per learning area in `areas` (default all, always in `LEARNING_AREA_LEVELS` order). Returns a `data.frame` with columns `learning_area`, `theta`, `se`, `n_items` (items with a difficulty, i.e. what the estimate is based on), `n_provisional` (how many of those only have a preliminary difficulty, `item_provisional()`), one row per requested area. Areas are estimated independently, so leaving some out doesn't change the others; a future joint model across areas would break that (and the practised-areas-only rule below) |
| `item_provisional(items)` | Logical per item: `irt_provisional = 1` in the item DB (preliminary difficulty, e.g. estimated before enough answers existed). Pools without the column count as calibrated throughout |
| `compute_and_save_ability(user_id, session_token, items)` | Pulls the user's full response history, drops skipped responses, then dedupes to the **latest non-skipped attempt per item** via `latest_attempts()` (so an item answered and later skipped counts with its last real answer, instead of dropping out) (`R/utils.R`), then estimates and persists to `db_ability.sqlite` (`estimate_competency(..., areas = practised)`, `db_write_ability()`) **only the learning areas practised (answered, not skipped) since the last saved estimate**, each from its full history, one row each; the other areas are neither estimated nor written and keep their latest row. Writes nothing if no area was practised. The single call site both the login-time auto-check (`R/server.R`) and the dashboard's refresh button (`R/mod_dashboard.R`) use — see that module's section below for the full trigger/persistence design |

The difficulty `b` comes from the `irt_diff` column in `db_item.sqlite`. Items with a missing `irt_diff` are silently excluded from estimation. If the difficulties were calibrated under a 2PL model, they are not exactly Rasch difficulties; recalibrating them under 1PL (item authoring lives in `../tigertools`) would make the estimates consistent.

### `R/utils.R`

#### Math/LaTeX rendering

Items and feedback can contain LaTeX math delimited by `$...$` (inline) or `$$...$$` (display). The rendering pipeline:

1. **`protect_math_delimiters(text)`** — pre-processes text before passing to `markdownToHTML`:
   - Protects fenced code blocks (```` ``` ```` / `~~~`, e.g. R code or error output containing `$`) as a whole, then inline code spans (`` `...` ``), from math detection; both are restored verbatim afterwards
   - Escapes `*` and `_` inside math regions (prevents `<em>` injection by commonmark), display regions set aside while the inline ones are escaped (the inline pattern matched inside `$$…$$` too and escaped it twice, so until Nov 2026 every display formula showed `x_i` as a literal underscore)
   - Turns every `%` in math (written `%` or `\%`) into a TeX percent sign: a bare `%` starts a TeX comment and hid the rest of the formula (items 147, 151, 164, 171 write `$%_j = …$`), and markdown turns a written `\%` into a bare `%`
   - Converts `$$...$$` → `\\[...\\]` and `$...$` → `\\(...\\)` (double backslashes because commonmark strips one layer during the markdown pass)
2. **`render_md(text)`** — calls `protect_math_delimiters` then `markdown::markdownToHTML(fragment.only=TRUE)`, then `render_math()`, then `format_code_blocks()`
   - **`render_math(html)`** renders every `\(…\)` / `\[…\]` **on the server with KaTeX** (the `katex` package: KaTeX 0.16.9 in `V8`, about 0.5 ms per formula), as KaTeX HTML with MathML for screen readers; code (`<pre>`, `<code>`) is left alone. A formula KaTeX can't parse shows as red TeX with the error as tooltip (`throwOnError = FALSE`); `tests/testthat/test-utils.R` renders the sample pool's formulas, `dev/check_deploy_dbs.R` the real pool's (all 1,235 render, Nov 2026)
3. **`format_code_blocks(html)`** — every fenced code block (`<pre><code>`) gets a header bar (`.code-block-head`: „R“ or „Ausgabe“, and a „Kopieren“ button) and, if it's R code, **syntax highlighting by `highr::hi_html()`** (classes `.hl.kwd`/`.hl.com`/`.hl.num`/…, colours in `app.css`: Quarto's **a11y** style, `a11y-light.theme`, mapped onto highr's classes; picked in Nov 2026 from a comparison with Quarto's arrow/github/atom-one-light and knitr's edit-xcode, for its contrast, every colour ≥ 5 : 1. Its keywords are red, which is close to the „wrong“ colour, but `function`/`if`/`in` are rare in the items). Done in R, not by a JS library: nothing to download (same reason as the bundled fonts), and it survives every `renderUI`. The items' fences have no language tag, so „R code?“ is decided by `parse()`: blocks that don't parse are console output (error messages, `> ` prompts, e.g. items 85 and 97) and stay plain, since highr's regex fallback colours words like „in“ in error text. The copy button copies the code as typed (one delegated `ClipboardJS('.code-copy-btn')` in `www/js/practice.js`, „✓ Kopiert“ like the ID badge; ClipboardJS also works without HTTPS). Applies wherever `render_md()` is used: stimulus, MC options, feedback, inspect, FAQ. Inline code (`` `x` ``) is unchanged. `highr` is a direct dependency (`DESCRIPTION`, `rproject.toml`; it was in `rv.lock` already via knitr).
4. **The browser only gets KaTeX's stylesheet and fonts** (`www/katex/`, 0.16.9 from npm like the package's version, MIT, only the `.woff2` fonts, which every current browser takes first), no math script and no typesetting, so an item shows at once with its formulas. Until Nov 2026 it was MathJax 2 via `shiny::withMathJax()` from `mathjax.rstudio.com`: slow, drew every formula twice (fast preview), each practice output re-typeset the whole page, and raw `\( … \)` showed until then (MathJax 3, bundled, was tried on branch `feature/mathjax3`: fast, but still typesetting in the browser). **A new practice item is revealed in one step** (`www/js/practice.js`): the practice outputs carry the class `.reveal-output` and their content a `data-reveal-key` (the item id); on `shiny:value` a new item's outputs (stimulus, options) are hidden (`.reveal-pending`), wait for their insertion and images and the fonts, and are revealed together with a short fade (`.reveal-enter`); meanwhile the view keeps its height, and if the card's top was scrolled away, the new item starts at its top. A 1.5 s timeout shows everything anyway. Dependency: `V8` needs `libnode-dev` on Ubuntu, which `deploy/build.R` gets from the sysreqs API like any other.

#### Other helpers

| Function | Description |
|---|---|
| `get_answeroptions(item)` | Extracts non-NA values from `answeroption_01`…`answeroption_06` |
| `get_feedbackoptions(item)` | Extracts non-NA values from `if_answeroption_01`…`if_answeroption_06` |
| `parse_answer_correct(x)` | Parses the text `answer_correct` (`"2"`, `"1;3"`, or a legacy integer) into an integer vector of option indices; empty for NA. Use this everywhere instead of `as.integer(item$answer_correct)` |
| `evaluate_answer(item, answer_idx)` | MC only. Returns `"correct"` or `"incorrect"` — never `"skip"`, which is the skip button in `mod_practice.R`, not an answer option |
| `parse_numeric_input(x)` | Numeric items only. Parses a typed string to a number, accepting both `.` and `,` as the decimal separator (`gsub(",", ".", ...)` before `as.numeric()`); returns `NA_real_` for empty/unparseable input |
| `get_numeric_options(item)` | Numeric items only. One row per non-empty option: `idx` (the option's **column position** 1–6, not a compacted index — unlike `get_answeroptions()`, a gap in the option columns doesn't shift later options), `value`, `lower`, `upper`, `feedback`, `is_correct`. Bound columns missing from an unmigrated DB read as NA (= exact match) |
| `evaluate_numeric_answer(item, typed_value)` | Numeric items only. Implements "Numeric item rules" (see Databases): an option matches if `lower ≤ typed ≤ upper`, or exactly its value if either bound is NA (a ~1e-9 relative epsilon only absorbs float noise). Overlapping ranges shouldn't exist in validated items; if they do, the lowest-numbered option wins. Returns `list(matched_idx, result)` where `matched_idx` is the column position and `result` is `"correct"` (option listed in `answer_correct`) / `"incorrect"` / `"unmatched"` (never `"skip"` — that's the caller's dedicated skip action, not a matching outcome) |
| `build_response_row(item, answer_idx, user_id, session_token, typed_value = NA_real_, skipped = FALSE, practice_mode = "standard")` | Constructs the `data.frame` row written to `db_user.sqlite`. `practice_mode` is `"retry"` or `"ai_feedback"` for answers from a queue started on the dashboard (see `dashboard_queue`), metadata only. `answer_idx` is `NA` for an unmatched numeric answer or a skip; `typed_value` is numeric-only (`NA` for MC rows); `skipped` is passed as `TRUE` only for the skip button (MC and numeric alike) — never inferred from the selected option. `bool_correct` is `NA` only for a skip (excluded from IRT scoring); an **unmatched numeric answer is `FALSE`**, it counts as wrong (decided deliberately: it was definitely not the right value; before, it was `NA` like a skip) |
| `latest_attempts(user_data)` | Keeps only the most recent response per `id_item` (by `id_datetime`), not the first. Used exclusively to build the input to the ability estimate (`compute_and_save_ability()`) |
| `build_ability_rows(competency, user_id, session_token)` | Reshapes an `estimate_competency()` result into the `data.frame` written to `db_ability.sqlite` — one row per estimated learning area, all sharing a single `computed_at` timestamp (one update) |
| `local_date(x)` | Calendar date of a Unix timestamp (`id_datetime`, `computed_at`) or POSIXct in the **local** time zone, like `Sys.Date()`. Use it instead of `as.Date(as.POSIXct(...))`: plain `as.Date()` on a POSIXct counts in UTC, so right after local midnight it returned the previous day (calendar, "zuletzt geübt", and a mistake from 00:30 was retryable at once). Caught by the retry test failing just after midnight |
| `read_secret(env_var, file_name, dir)` | A secret (semester code, later the LLM API key): the env var if set, else the first non-empty line of `file_name` in the DB folder (`TIGER_DB_DIR`), trimmed; `""` if neither. Read on every use |
| `safe_sample(x, size)` | `sample()` that handles `length(x) < size` gracefully |
| `css_href(path, href)` | Appends the file's mtime as `?v=` for cache-busting the stylesheet and script links in `ui.R` (`www/css/`, `www/js/`); falls back to the bare `href` if the file isn't found |
| `is_img_path(x)` | Returns `TRUE` for strings ending in `.png/.jpg/.jpeg/.svg/.gif` |
| `add_item_image_path(dir)` | Serves `img_item/` from the DB folder (`ITEM_IMG_DIR()`) via `shiny::addResourcePath()`, called by `app_ui()` at startup. Does nothing if the folder doesn't exist (the deploy check reports missing images) |
| `stimulus_img(src)` / `answer_img(src, style)` | Item images that **enlarge on click** (practice and inspect alike). A stimulus image is itself the button (`.is-zoomable`, `role`/`tabindex` for the keyboard). An answer image sits inside its option's `<label>`, where a click selects the answer, so it gets a magnifier button in its corner (`.img-zoom-btn`, `data-zoom-src`) and the image click keeps selecting. The enlarged view is one native `<dialog>` (`.img-zoom`, created on first use in `www/js/practice.js`): scaled to fit the window, small images up to 3×, closed by Esc, a click or ×, focus returns to the image |
| `item_id_badge(id_item, input_id, class)` | Click-to-copy item-ID badge shared by `mod_practice.R` and `mod_inspect.R`, built on `rclipboard::rclipButton()` for the `bslib::tooltip()` hover label. `input_id` must be the caller's `ns("copy_item_id")` — a fixed, namespaced ID, since each module is instantiated once. **Never observed server-side, on purpose** — confirmed against `shiny.js`: `unbindInputs()` (run before every `renderUI` re-render) tears down the JS binding but never calls the client's `InputNoResendDecorator.forget()`, so a freshly recreated `actionButton` resends its reset value (`0`), which differs from the cached post-click value and gets treated as a genuine change. Since both badges live inside a `renderUI` that reruns on every item change, a server `observeEvent` on this input would fire "copied" on every item advance, not just on real clicks — confirmed by testing this exact scenario with a debug observer before settling on the client-only approach. The "✓ Kopiert" confirmation is instead a single, page-lifetime `ClipboardJS('.practice-item-id-btn').on('success', …)` listener registered once in `www/js/practice.js` (`DOMContentLoaded`), never per-render. |

### `R/mod_home.R`

Landing panel shown immediately after login. Displays a personalised greeting as the page title (`.page-intro`, above the card like the FAQ's title), a card „So funktioniert tigeR“ with the three-step explanation (three columns from 992 px; a normal card header and padding — before, greeting, divider and a small-caps label shared one card with its own 24 px padding) and two buttons (`.home-actions`, side by side from 576 px): "Jetzt üben" (filled, the main action) and "Fortschritt ansehen" (outlined, the Fortschritt tab's icon); the links to pandar and otter are FAQ answers, see `R/faq.R`. The buttons call the `go_train` / `go_progress` callbacks passed from `server.R`, which use `bslib::nav_select()` with the **app-level session** (not the module session) to switch tabs. If you need to add cross-tab navigation from a module, always capture `session` in `server.R` and pass it via closure — `bslib::nav_select()` uses `getDefaultReactiveDomain()` which resolves to the module session inside a module server.

### `R/mod_faq.R` / `R/faq.R`

The FAQ tab. The questions are **data** in `R/faq.R`: `faq_entries()` returns a list of `list(topic, q, a)` (answer in Markdown, rendered with `render_md()`; `CONTACT_EMAIL` is filled in via the function's `contact` argument), `FAQ_TOPICS` fixes the topic order, and `faq_section()` renders one closed `bslib::accordion` per topic. **To add a question, add an entry**, nothing else. Keep the wording in sync with the app's labels, and keep the data-protection answer to what the app itself stores: the server (ShinyProxy) is run by the university, so the FAQ makes no claims about it, and it doesn't promise anonymity (username + responses are pseudonymous under the GDPR; details belong in a privacy policy). The links to pandaR (dataset documentation) and otter (R basics) are answers too; above the questions `mod_faq.R` shows the contact line. Static UI, no server part, built once at app start; one number in it is read from the item pool then: the difficulty answer says how many items currently have a preliminary (LLM-estimated) difficulty (`provisional_item_count()`, the `irt_provisional` column; the sentence is left out if the pool has no such column). On ShinyProxy every session starts its own container, so it's always current; locally, restart after changing the pool. Tests: `tests/testthat/test-faq.R`.

### `R/legal.R` (Impressum & Datenschutz, footer)

One public page, `legal_panel` in `ui.R` (not a tab: its nav link is hidden in `app.css` like `home_panel`'s), works before login like the FAQ. It's reached from the **footer on every page** (`app_footer()`, passed as `page_navbar(footer = ...)`): "tigeR · Goethe-Universität Frankfurt" and the link „Impressum & Datenschutz“, an `actionLink("show_legal")` whose observer in `server.R` sits **before** the auth gate. The footer is **fixed to the window's bottom**, so the link is always in view (in the page flow it only showed after scrolling to the end). Its height is the token `--footer-h`, and everything else at the bottom sits above it: the body's bottom padding, the practice view's sticky button bar and options column, the feedback's `scroll-margin` (and the scroll check in `practice.js`), Shiny's notification panel. Keep them in sync when adding something sticky at the bottom. For the padding to work, `app.css` overrides bslib's fill page (`body.bslib-page-fill { height: auto; min-height: 100vh }`): with it the body was exactly the window's height and long tabs overflowed it. Below 576 px the footer shows only the link. The sections are data (`legal_sections()`, Markdown, rendered like FAQ answers, links in a new tab), one card each. **Final text** since Nov 2026 (it replaced a provisional one taken from pandaR). Keep what tigeR stores in sync with the FAQ answer; no claims about the server or cookies, no anonymity promise. The footer names the lab too; it shows only from 992 px (`.app-footer-lab`), and the name ends in "…" rather than pushing the link away. Tests: `tests/testthat/test-legal.R`.

### `R/ai_feedback.R` / `R/ai_feedback_card.R` (AI feedback)

> **Status:** backend and dashboard card done and tested (`test-ai-feedback.R`, `test-ai-feedback-card.R`, model mocked; fixtures in `helper-ai.R`). FAQ ("Was ist das „Persönliche Feedback“?", how it differs from "Zum Nacharbeiten", "Was bekommt die KI …?", and the stored data) and the privacy page (section "Persönliches Feedback (KI)") describe it; `test-faq.R`/`test-legal.R` check both say the same. Change them when what is sent or stored changes. Try the backend without the app: `rv run dev/try_ai_feedback.R [user] [--force]`. Ported from the kiwi prototype (`kiwi/ai_feedback/`, its `TECHNICAL_DOCUMENTATION.md` explains the prompt design and the model comparison).

A short personal summary plus up to three recommended sources, written by a language model via the university's LiteLLM API (OpenAI-compatible, `ellmer::chat_openai_compatible()`). **Only levels go to the model, as words**: no θ, no SE, no user id. The model picks sources by id from a preselected list (`ai_schema()` restricts `topic`/`resource_id` to enums), so titles and links always come from the source list and can't be invented.

- **Same levels as the dashboard:** `ai_learning_status(comp)` takes the dashboard's `competency()` snapshot (`latest_ability()`) and uses `competency_label()` and `certainty_dot_count()`; the dots go to the model as `AI_EVIDENCE_WORDS` (niedrig/mittel/hoch), and the system prompt explains them as "how sure the level is" (could be a level higher or lower: few answers *or* close to a boundary), not as "few answers". The prototype had its own thresholds; don't reintroduce them.
- **Focus topics** = the first `AI_FOCUS_TOPICS` (3) of `rank_weak_areas()`, the "Zum Nacharbeiten" ranking, so both cards talk about the same areas. Areas with < `WEAK_AREA_MIN_ITEMS` stay in LERNSTAND but can't be focus topics. **Which one to start with is the model's call** (decided: it may differ from "Zum Nacharbeiten"). `ai_select_resources()` filters the source list by area and level (`competence_min`/`max` are `COMPETENCY_SCALE` indices), shuffles, keeps one per learning function first, caps at `AI_MAX_RESOURCES_PER_TOPIC`.
- **Runtime settings are in the DB folder**, read on every request (SFTP, no build): `ai_config.json` (`ai_config()`: `enabled`, `models` in fallback order, `model_labels` shown to students, `model_args` per model, e.g. `{"chat_template_kwargs": {"enable_thinking": false}}`, `{}` = send nothing extra; `cooldown_minutes` (240; 0 while testing), `daily_limit`, `timeout_seconds`, `max_tokens`, `reasoning_effort`, `base_url`). **Missing/unreadable/no models = off** (the kill switch is `"enabled": false`). `ai_lookup.csv` (`read_ai_lookup()`, checked by `ai_lookup_problems()`; Excel's logical columns are read in any spelling). **The system prompt `ai_system_prompt.txt` is there too**, not in the package (decided Nov 2026: tuned more often than the code, and kept out of the public repo). It must still match the code: the placeholders `[[EVIDENCE_1]]`…`[[EVIDENCE_3]]`, the user prompt's blocks (LERNSTAND, FOKUSTHEMEN, RESSOURCEN) and the schema's fields (`AI_PROMPT_REQUIRED`, checked by `ai_prompt_problems()` in the deploy check). Missing = feature off. Tests use a stand-in (`test_prompt()` in `helper-ai.R`). Every feedback stores the version, and the `prompt` table the version's full text, so prompt changes on the server stay traceable. The key: `read_secret("TIGER_LLM_KEY", "llm_key.txt")`; on the server `llm_key.txt` in the DB folder, uploaded by us with `-rw-------` (decided with the admin, Dec 2026: no `container-env`, no admin step), and left out of downloaded copies of the folder.
- **When a student may ask** (`ai_feedback_status()`): feature on and key present → an area qualifies (`no_data`) → `cooldown_minutes` (240) since the last feedback (`cooldown`) → today's API calls of all users < `daily_limit`. Each state has a German `notice`. **The cooldown is the only limit per student, a newer estimate isn't required** (decided: a student unhappy with a feedback can get another on the same estimate after the cooldown; the sources are drawn anew each time). A rule "only with a newer estimate" existed briefly and was dropped.
- **Async, no extra R process:** `ai_query_model()` uses `chat_structured_async()` (a promise, httr2 underneath), so the session stays usable; the card runs it in an `ExtendedTask`. The prototype's two mirai daemons would have meant two extra R processes per ShinyProxy container. `ai_feedback_run()` and `ai_try_model()` are `coro::async()` functions (readable loops with `await()`); **coro can't compile `x <- if (...)` in an async body**, that's why `ai_feedback_finish()` is a plain function. `await` is in `globalVariables()`.
- **Fallback chain:** models in config order, skipping those blocked (any user) after an `AI_BLOCKING_ERRORS` outcome (`timeout`, `connection`, `unavailable` = HTTP 4xx/5xx, e.g. a removed model) in the last `AI_BLOCK_MINUTES`; all blocked = try all. A bad answer (`invalid`) doesn't block. HTTP 429 (`rate_limit`) is the key's limit: wait `AI_RATE_LIMIT_WAIT_S` and ask the same model again (`AI_RATE_LIMIT_TRIES`), then give up without trying others. An answer breaking the format rules (`ai_check_format()`: length × `AI_FORMAT_TOLERANCE`, `AI_FORBIDDEN_WORDS` matched at word starts) is kept only if no other model gives a clean one (saved with `format_ok = 0`). Students see which model wrote it, and a notice when it wasn't the first (decided: they should know).
- **ellmer is pinned to 0.4.1 and httr2 to 1.2.2** (URL entries in `rproject.toml`, from the CRAN archive): ellmer ≥ 0.5.0 / httr2 ≥ 1.2.3 need rlang ≥ 1.3.0, and `rv add ellmer` wanted to replace ~30 locked packages. (rlang still moved 1.2.0 → 1.3.0 in that sync, nothing else did.) Settings read by ellmer: `options(ellmer_timeout_s, ellmer_max_tries = 1)`, set per call.

### `R/mod_register.R`

Self-registration form on the login panel, gated by a shared **semester code** (`Sys.getenv("TIGER_REG_CODE")` — must be set in the deployment environment; if unset, registration shows an error telling the student to contact `CONTACT_EMAIL` instead of silently failing). Validates, in order: all fields non-empty → username matches `REG_USERNAME_PATTERN` (`constants.R`, 3–30 alphanumeric/`._-`) → password ≥ `REG_PW_MIN_LENGTH` chars → passwords match → semester code matches. On success, `db_register_user()` inserts into `credentials_db` (rejecting duplicate usernames with a `"username_taken"` condition, which is deliberately **not** counted toward the attempt lockout below — a taken username isn't a guessing attempt) and reloads the session so `shinyauthr::loginServer()` picks up the new row.

**One account per session:** after a successful registration a `registered` `reactiveVal` locks the form (guard at the top of the submit handler, fields and button `shinyjs::disable()`d) until the reload to the login 1.8 s later. Before, a second submit in that time, e.g. with another username, created a second account; double clicks are caught too, since Shiny runs a session's events one after another. A new account after the reload is still possible: tigeR stores no identity on purpose, so it can't tell two accounts of one person apart (only the university's single sign-on via ShinyProxy could). Test: `tests/testthat/test-registration.R`, verified to fail without the guard.

**Brute-force mitigation**, entirely in-module `reactiveVal`s (`attempts`, `locked`), not persisted:
- A fixed `Sys.sleep(REG_ATTEMPT_DELAY_S)` on every submit attempt (rate limiting)
- After `REG_MAX_ATTEMPTS` failed semester-code guesses (or non-`username_taken` DB errors), the form locks until the page is reloaded

### `R/mod_selector.R`

Renders one **row per learning area**, each with a pill-style "chip" toggle per item type (`Inhaltlich` / `R-Code`) — built from plain `tags$input`/`tags$label` HTML (a hidden checkbox + a `<label>` styled via the adjacent-sibling `:checked` selector in `.sel-chip`/`.sel-chip-input`), not `checkboxInput()`, same rationale as the old matrix: full CSS control over layout. A header row above the list holds one "select all" chip per item type (`type_all_1`/`type_all_2`, ids `cell_i_j` where `i` = type index, `j` = area index) — clicking it drives every cell checkbox of that type via `updateCheckboxInput()`. There is no per-area or global "select all" (deliberately dropped — only 2 chips per area made it redundant).

The reactivity is flat: cell checkboxes → `selected_combos()` → `filtered_items()` → submit handler. There's no separate selection-summary text — the selection is already visible from which chips are highlighted, and the max-available count already appears in the "Alle (N)" preset label, so a redundant summary line was removed. No `reactiveValues` bool matrix; each cell is read directly via `input[[paste0("cell_", i, "_", j)]]`.

Each chip shows a live count (`output$count_i_j`) — total or new-only depending on the "Nur neue Aufgaben" switch (`input$only_new`) — and, when that switch is off, an orange `.sel-chip-badge` showing how many of that cell's items are new (`output$badge_i_j`). **"Neu" means not answered yet**, with the dashboard's definition (`answered_ids()` uses `answered_rows()`): an item that was only skipped stays new, so it matches the coverage card's "noch offen" and can still be drawn (before, any row, skips included, made an item "not new"). A single `observe()` block re-evaluates every cell whenever `only_new` or the new-item counts change: cells with zero new items are `shinyjs::disable()`d and auto-unchecked via `updateCheckboxInput(..., value = FALSE)` — this is why `shinyjs::useShinyjs()` in `ui.R`'s header matters here, not just for `mod_practice.R`.

**Item count** is a stepper (`n_minus`/`n_plus` buttons) plus preset buttons (5/10/20/"Alle (N)", shortened from "Alle verfügbaren (N)" so the count fits one row) — deliberately not a slider or `numericInput`: with a pool that keeps growing, a linear slider's usable range (students realistically want 5–30 items) would shrink to a sliver of the track, and "Alle verfügbaren" needs to track the *current filtered selection*, not the pool's total size. The value lives in a plain `reactiveVal` (`n_items`), not a bound Shiny input — there's no widget whose `input$id` holds the number. A second `want_all` `reactiveVal` tracks whether the "Alle verfügbaren" preset is active; `effective_n()` resolves to `nrow(filtered_items())` when `want_all()` is `TRUE`, else `n_items()`. Any stepper/preset-5/10/20 click clears `want_all`. Tests that need a specific count call `n_items(<value>)` directly inside `testServer()`'s `expr` (which runs in the module's own environment) rather than `session$setInputs(n_items = ...)` — see `selector_cell_inputs()` in `helper-modules.R`.

**Layout** (`.sel-layout`): three cards, stacked on narrow screens; from 1200 px the area list on the left and, in a side column (`.sel-side`, 22–26 rem) as tall as the area list (step 2 takes the extra height, „Starten“ at its bottom; before, the right column ended ~180 px earlier), the count card (`.sel-choice`: „Nur neue Aufgaben“, the item count in one row, „Starten“ full width) above the direct lookup. The two cards are **numbered steps** (`sel_step_title()`, `.sel-step-num`, like the home page's circles): „1 Themenbereiche wählen“, „2 Anzahl festlegen und starten“; the direct lookup is the alternative to both, so it has no number. The count row is two groups (`.sel-count-group`: −/+ stepper, presets) with a divider, which wrap as whole groups on a phone. The area rows keep their chips in one column under the select-all chips at every width: from 576 px a row never wraps (a long area name wraps its own text), below 576 px every row is stacked (name above its chips) and the header row drops its empty name cell; before, wrapped rows put their chips left while the select-all chips stayed right. Before, it was one full-width card whose rows had ~700 px of nothing between the area names and their chips on a laptop. The input ids didn't change, so the server part is the same. In the side column, a second `bslib::card` (headed "Spezifische Aufgabe auswählen") holds a **direct item lookup by ID** — for students who want to jump straight to one known item (e.g. to show a lecturer), rather than a randomized selection. The ID input and its button are wired via Bootstrap's `.input-group` (not custom flex/height CSS) so they auto-align without fighting the box model by hand; `flex-wrap: nowrap` and a growing field keep both on one line in the narrow side column, and below 576 px the button just says „Ansehen“ so the field keeps room for a five-digit ID. Submitting a valid ID sets `inspect_id`, **not** `practice_ids` — this deliberately does not enter the practice queue (see `R/mod_inspect.R`). An unrecognized ID shows a warning notification and leaves state untouched.

### `R/mod_practice.R`

`mod_practice_ui(id)` — mounted once at login and never remounted (see "Train panel view switching" above), so it holds no per-item or first-item state; it only sets the pre-first-item default (`num_wrap` `shinyjs::hidden()`).

**Layout:** from 992 px the item card has two columns (`.practice-layout`): stimulus left (`.practice-stimulus-col`), answer options right (grey section). The options column is **only as wide as its content, at most half** (`fit-content(50%)`, at least 14rem): options like "A" to "D" get a narrow column and leave the width to the stimulus (a fixed half left a large empty grey area there), long text or image options take up to half. The stimulus is top-aligned; **the options are vertically centred** in their grey column. **Both columns are `position: sticky`** (on the right the inner `.practice-answers-inner`, so the grey section still reaches the card's end): whichever is shorter stays in view while the page scrolls through the longer one, so long or image answer options don't push the question out of view, and a long stimulus doesn't push the options away. The options stick to the bottom too (above the button bar), so centring never pushes them below the screen. No inner scrollbars on purpose. Narrower screens stack both. Below the card, the **feedback** after the check, full width (`.practice-feedback`; tried and rejected: under the stimulus in the left column — it kept the selected answer and the explanation side by side for long items, but full width reads in fewer lines and is in the same place for every item), then one button row (`.practice-actions-bar`): "Neue Auswahl" left, skip / check / next right (`.practice-actions`); from 992 px the row sticks to the bottom of the screen. After a check, `www/js/practice.js` scrolls the feedback card into view if it lands below the screen. Sticky needs every ancestor without its own `overflow`, hence `overflow: visible` on `.practice-card` and its body (bslib sets it by default); a sticky column can only move within the card, so at the very end the shorter column's bottom lines up with the card's.

**Feedback** is rendered by `mod_practice.R` itself (`output$feedback`, built by `practice_feedback_card(item, res)` for MC and numeric items alike: option feedback, `SKIP_FEEDBACK`, or the fixed "Antwort nicht erkannt" text), not by the answer modules, so the layout can place it on its own. MC shows no card for an option without feedback text, numeric always shows the header.

**"Problem melden"** (`R/item_report.R`, Dec 2026): a button right of "Neue Auswahl" (`.practice-actions-left`, `.practice-report-btn`), shown after the check **or the skip** (a broken item is often the one skipped), hidden again on the next item. It **unfolds the form in the page**, above the button row below the feedback, and scrolls it into view (`item_report_form()`, `output$item_report`, rendered fresh for each attempt with `hidden`; the toggle is client-side, `data-report-toggle` in `www/js/practice.js`, shared with the AI card's "Problem melden", so the button is a plain `<button>`, not an `actionButton`). Not a modal window (tried and dropped, Dec 2026): it covered the item, which students may want to refer to while typing. The form, titled "Problem mit dieser Aufgabe melden", has checkboxes for `ITEM_REPORT_REASONS` (codes stored, labels shown: item_error, solution_wrong, unclear, display_broken) and a comment ("Kommentar", max. `ITEM_REPORT_MAX_CHARS`); "Abbrechen" (folds it away) / "Melden"; "Melden" sends both in one event (`input$item_report`, a plain button with `data-item-report`, handled in `www/js/practice.js`), and with both empty shows a hint instead (`.item-report-empty`). The server takes the item and the result from its own state (`current_item()`, `state$result$category`), never from the browser, and refuses a report before the check or a second one for the same attempt (`state$reported`, reset by `finish_check()`). Then the form is gone, a notification says "Gemeldet, danke!", and the button reads "Gemeldet", disabled for that attempt. Practice only, not in `mod_inspect.R` (decided). Stored in `db_item_feedback.sqlite` with the username (decided: to look up the answer in `db_user.sqlite`), see Databases; `dev/item_feedback_report.R` lists the items reported most. FAQ ("Ich habe einen Fehler in einer Aufgabe gefunden", "Welche Daten speichert tigeR?") and the privacy page describe it; `test-faq.R`/`test-legal.R` check that. Tests: `test-item-report.R`.

Two separate `renderUI` outputs, to avoid unnecessary re-renders:

- **`output$item_stimulus`** — only invalidates when `current_item()` changes (i.e., when moving to a new item). Never re-renders on check.
- **`output$progress_bar`** — also shows the current item's `id_item` next to "Aufgabe X von Y", so a student stuck on a question can report its ID (e.g. to a lecturer) without needing the separate lookup flow in `mod_selector`. Built with `item_id_badge()` — same component and behaviour as `mod_inspect.R`'s.

**Answer rendering is delegated**, not inline. `mod_practice_server` registers both `mod_mc_answer_server` and `mod_numeric_answer_server` as children — always both, regardless of the current item's mode, same "register once" pattern as the top-level modules — and the UI mounts both `mod_mc_answer_ui("answer_mc")`/`mod_numeric_answer_ui("answer_num")` inside `div(id=ns("mc_wrap"), ...)`/`div(id=ns("num_wrap"), ...)` wrappers. Only one is ever visible; `mod_practice_server` toggles that via `shinyjs::show()`/`hide()` on `mc_wrap`/`num_wrap` in an `observe()` keyed on the current item's `answer_mode`. Neither wrap is remounted per item — see `R/mod_numeric_answer.R` below for why that matters specifically for the numeric module's input field.

**Child-module contract** (`mod_mc_answer_server`/`mod_numeric_answer_server`, see their own files): each takes `item` (reactive single-row item `data.frame`), `checked` (reactive logical), `result` (reactive list) from the parent, and returns `list(raw_answer, ready)`. The children are pure UI/input components — they render and report the raw input, and after the check only color it (the feedback card is the parent's, see above); `mod_practice.R` owns evaluation (`evaluate_answer()`/`evaluate_numeric_answer()`) and the DB write, so scoring logic lives in one place, not duplicated per answer mode.

**Answer coloring** is done via CSS classes:

- `.radio-result-correct`, `.radio-result-incorrect`, `.radio-result-skip` — defined in `app.css`, MC only
- **Skipping** is one "Aufgabe überspringen" button (`input$skip`) owned by `mod_practice` itself, in the action row left of "Antwort prüfen", for MC and numeric items alike — not an answer option in the item DB (the old trailing "Frage überspringen." / `www/skip.png` MC option was removed from the pool by a since-deleted migration). It's shown/hidden together with "Antwort prüfen", calls `finish_check("skip")` (→ `skipped = TRUE`, `selected_option`/`bool_correct` NA), and the child modules render the "Übersprungen" card with `SKIP_FEEDBACK`. No option needs to be selected to skip

**State** is managed by a `reactiveValues` object inside `mod_practice_server`:
```r
state <- reactiveValues(pos = 1L, checked = FALSE, result = NULL)
```
`pos` is the index into `practice_ids()`. `result` (once `checked` is `TRUE`) is `list(category, answer_idx, typed_value)` — `category` is `"correct"`/`"incorrect"`/`"skip"`/`"unmatched"` (the last only for numeric items); this is what the answer child modules read to color their post-check view, and what `practice_feedback_card()` is built from. Moving to the next item increments `pos`; finishing all items sets `practice_ids(NULL)` to return to the selector.

### `R/mod_mc_answer.R` / `R/mod_numeric_answer.R`

Child modules of `mod_practice.R` (see above for the contract and dispatch pattern). `mod_mc_answer.R` renders the options once per item (its `renderUI` depends on the item only). **The check doesn't re-render them:** the result is marked on the options already shown in the browser (`mc_mark_result` message, `www/js/practice.js`: the selected option gets its result classes, all are disabled, the others dimmed via `.is-dimmed`). Re-rendering them on the check (as until Nov 2026) made them flicker on every check and skip, and with MathJax showed their formulas as raw LaTeX until they were typeset again.

`mod_numeric_answer.R` is different in three ways:

- The input is a plain **text** field (not `type="number"`), so both `"3.5"` and `"3,5"` are typeable; `parse_numeric_input()` normalizes the locale.
- Its result can additionally be `"unmatched"` (typed value in no option's range): scored as wrong, the field gets the `incorrect` border, and the parent's feedback card shows a fixed fallback message ("Antwort nicht erkannt": "Deine Antwort ist leider falsch. Sie passt zu keinem der typischen Fehler …").
- **Its input field is static UI**, never remounted per item (unlike `mod_mc_answer`'s radios) — nothing in this module re-renders. After check, the input row stays visible (like MC's radios): the field is `shinyjs::disable()`d with the typed value kept and gets a `.numeric-result-*` border class; all of that is reset (cleared, re-enabled, un-colored) on the next item.

The **UI itself** is a purpose-built `.numeric-answer-card` (see CSS table below) — deliberately not styled to reuse MC's `.answer-option` list-row classes, since a single numeric field isn't a list of choices and looked like a bolted-on afterthought when it borrowed that styling.

### `R/mod_inspect.R`

Read-only "item overview" shown when a student looks up an item by ID in `mod_selector` (`inspect_id` reactive, set in `server.R`). Conceptually distinct from practice: the student isn't attempting the item, so **`db_write_response()` is never called** here — nothing in this module touches `db_user.sqlite`, keeping the response log and IRT competency estimate uncontaminated by lookups.

The stimulus and all answer options render immediately, but the correct answer and all per-option feedback texts stay hidden behind a `revealed` reactive (`FALSE` until the "Antwort & Feedback anzeigen" button is clicked, reset whenever `inspect_id()` changes) — a deliberate one-click gate so a mistyped/curious ID lookup doesn't instantly spoil the answer. The "Zurück zur Auswahl" button sets `inspect_id(NULL)`.

`output$item_answers` branches on `item$answer_mode`:

- **MC** (unchanged): every option shown; once revealed, the correct option is highlighted using the same `correct_answer_txt`/`correct_answer_img` classes `mod_practice.R` uses (suffix chosen from `item$type_answer`, same as practice — don't hardcode `_txt`), and *every* option with feedback text gets its own `.feedback-card`.
- **Numeric**: before reveal, a placeholder message ("Numerische Aufgabe — Antwort ausgeblendet") is shown instead of any option list. After reveal, only the *correct* value(s) — every option listed in `answer_correct`, each with its accepted range ("akzeptiert: X bis Y") if bounds are set — and their own feedback are shown; the other distractor values/feedback stay hidden even after reveal, deliberately unlike MC. Distractor feedback for numeric items is meant to be discovered by actually typing that value in practice mode, not read off the inspect view.

### `R/mod_dashboard.R`

> **Status: mockup.** The 1PL IRT competency estimate and its thresholds/labels below are a placeholder to demonstrate the dashboard concept, not an empirically validated model. Replacing it with an AI-assisted, empirically derived competency dashboard is the scope of the follow-up **"kiwi"** project — don't treat the current θ cutoffs or recommendation logic as settled design worth preserving during that work.

**User data:** `write_trigger → user_data` (all responses, re-read after every answer). The bottom sections compute everything from `user_data()` via pure helpers in `R/dashboard_details.R`.

**The ability (θ) estimate is persisted, not recomputed live.** It used to be computed live from the first attempt per item on every `write_trigger` tick — jittering after every single answered item, which isn't plausible (ability doesn't meaningfully shift within one sitting). It now works like this instead:

- The `competency` reactive no longer calls `estimate_competency()` directly. It reads the **latest saved row per learning area** from `db_ability.sqlite` (`latest_ability()`), reshaped to the same `learning_area`/`theta`/`n_items` shape `estimate_competency()` used to return — so the "Dein Lernstand" card can render it directly. Per area, not the latest batch: an update only writes rows for the areas practised since the previous one (see below), so areas can have different dates. The card header shows the most recent update of any area.
- A snapshot is written by `compute_and_save_ability()` (`R/irt.R`) — which itself dedupes to the **latest** attempt per item (`latest_attempts()`, `R/utils.R`), not the first — at two trigger points, both gated by `ability_needs_update()` (`R/db.R`: is there a response newer than the last saved snapshot?):
  1. **Silently at login** (`R/server.R`, right after `write_trigger`/`ability_computed_this_session` are declared) — catches up a student who practiced last session without ever visiting the dashboard. This one is gated **only** by `ability_needs_update()`.
  2. **On demand**, via "Lernstand aktualisieren" in the competency card's **header**, next to the date it changes (`ability_refresh_button()`, a quiet `btn-link`; why it's disabled is its tooltip; `input$refresh_ability` → `can_refresh_ability()` gates both the button's enabled state and the `observeEvent` handler), **or by "Feedback erstellen"**, which runs the same update first if it can, so the AI feedback is based on the current answers (`refresh_ability_now()`, shared by both). Before Nov 2026 it was "Fähigkeitsverlauf aktualisieren" in a card footer, and its `disabled = "disabled"` never disabled it (Shiny 1.14's `actionButton()` takes a logical `disabled`); it's `disabled = !can_refresh` now. This one is gated by `ability_needs_update()` **and** the per-login `ability_computed_this_session` flag (`R/server.R`), so the button can fire **at most once per login**.
- `ability_computed_this_session` (`reactiveVal(FALSE)`, declared in `server.R`) is set `TRUE` **only by `refresh_ability_now()`** (the button, or "Feedback erstellen" updating first: both the student's own action in this session), never by the silent login catch-up. See the bug callout immediately below for why that distinction is load-bearing, not incidental.
- `ability_version` (a local `reactiveVal`) is bumped after a button-triggered save to force `competency()` to re-read `db_ability.sqlite`; the login-time write doesn't need this since it lands on disk before the module's reactives first evaluate.

This also seeds a **history** in `db_ability.sqlite` rather than throwing the estimate away after each render — consumed by the "Fähigkeitsverlauf" trajectory chart described next. Each update (`computed_at`) writes **one row per learning area practised since the previous update**, not all seven: so each area's trajectory has a point exactly where it was practised, and the points' x positions differ between the panels. (Until Nov 2026 every update wrote all seven areas; such older batches just show extra points. The server's `db_ability.sqlite` starts empty, so none exist there.)

> **Bug, hit and fixed once — don't reintroduce it.** The first version of this feature had the login-time silent catch-up *also* call `ability_computed_this_session(TRUE)` after writing its snapshot. Symptom: a student who had any unprocessed data from a **previous** session (however small — even just one leftover response) would trigger the silent catch-up on login; that catch-up then latched the session flag *before the student had done any practice this session at all*. Every item they subsequently answered updated `db_user.sqlite` fine (unrelated code path), but the dashboard's refresh button stayed permanently disabled for the rest of that login, reporting "in dieser Sitzung bereits aktualisiert" — even though the student's brand-new practice had never actually been reflected in a saved θ snapshot. From the student's perspective this looked exactly like "I did items but it didn't save."
>
> The fix: the silent catch-up's job is only to clear out *stale, pre-session* data — it must never consume the session's one button-triggered-recompute allowance, since that allowance exists to gate *this session's own* new practice. `ability_computed_this_session` is therefore set **only** inside `mod_dashboard_server` (`refresh_ability_now()`, called by the button and by "Feedback erstellen"), never inside `server.R`'s login block. If you touch either trigger path again, keep them on separate gates: the login catch-up checks `ability_needs_update()` alone; the button checks `ability_needs_update() && !ability_computed_this_session()`.
>
> **Regression test:** `tests/testthat/test-server.R` — `"login's silent ability catch-up does not block the dashboard button for new in-session practice"`. This is an app-level `shiny::testServer(app_server, {...})` test (module inputs addressed as `"selector_1-cell_1_1"`, `"practice_1-check"`, `"dashboard_1-refresh_ability"`, etc.), not a `mod_dashboard_server`-level one — the existing `testServer(mod_dashboard_server, ...)` tests construct `ability_computed_this_session` as an already-correct externally-supplied `reactiveVal`, so they can't exercise a bug that lived in `server.R`'s login block. The test writes a stale pre-session response directly to `db_user.sqlite`, logs in (triggering the silent catch-up), then drives a **real** practice answer through the selector + practice UI (deliberately not a direct `db_write_response()` call — that would bypass `write_trigger` and mask the exact cache-invalidation path the bug lived in), clicks the refresh button, and asserts the new item is actually reflected in a fresh `db_ability.sqlite` batch. Verified to fail against the buggy version (reintroducing `ability_computed_this_session(TRUE)` in the login block) before being kept as the fixed-version regression test.

**"Fähigkeitsverlauf" trajectory** (`trajectory_section()`, `trajectory_panel_spec()`) plots the full `db_ability.sqlite` history — every saved batch, not just the latest — as **small multiples**: one small `plotly` chart per learning area in a CSS grid (`.traj-grid`) whose columns are at least 260 px and at least a quarter of the width — so it wraps by itself to 4 columns on a laptop (never 5, even on a wide screen), 3 below ~1076 px, 2 on an iPad and 1 on a phone. Not `bslib::layout_column_wrap()`: it can set a minimum column width but no maximum column count. It sits in a `bslib::accordion` panel below the top row (closed by default, like the other two sections; the accordion is where the detailed report will go too). Until there are ≥ 2 updates it shows a short note instead (a single point isn't a trajectory); areas without an estimate get a "Noch keine Schätzung" placeholder instead of a chart.

- **(i) next to the time switch** (`info_tip()`, `.traj-controls`): what a point is (a saved estimate, at most one per session, only for areas practised since) and that the bands are the competency levels. Not in the accordion header: a click there would also toggle the accordion.
- **Time-window switch** above the grid (`trajectory_window_switch()`, `TRAJECTORY_WINDOWS`: Gesamt / 4 Wochen / 2 Wochen), styled like the answer tree's toggle (`.lt-switch`). Plain buttons, **client-side**: each panel's spec carries the layout parts of every window (`windows`: x range, labels, note; `trajectory_window_axis()` computes each window's axis once for all panels), and `www/js/dashboard.js` swaps them in with `Plotly.react()`, no round trip; the choice is kept across dashboard re-renders. A window runs from `days` back up to now, starting exactly at its start, so the line from the last earlier estimate enters from the left edge. A panel with no estimate inside the window gets the note „In diesem Zeitraum nicht geübt“. Only the x range changes, no data is dropped.

- **One chart per area instead of one chart with 7 lines:** 7 crossing lines needed a color per area plus hover and a clickable legend to stay readable, and got messy anyway. The panels share their axes (`TRAJECTORY_Y_RANGE` = `THETA_RANGE` ± 0.25 so markers at the bounds aren't clipped; `trajectory_x_range()` for time), so they stay comparable.
- **Background bands = `COMPETENCY_SCALE`** (`competency_band_shapes()`), with a matching HTML legend (`trajectory_legend()`, `.traj-swatch`, same 20 % tint as the bands and the strips in "Lernstand im Detail", highest level first like the bands). The legend is the grid's **8th tile**, so with 7 areas it fills the free last cell at 4 and 2 columns (at 3 it sits next to the last chart). At 1 column it would land below all charts, so a CSS **container query** on `.traj-wrap` (< 532 px = two 260 px columns + gap) hides the tile and shows a copy above the grid instead. A point reads as "which competency zone", not as a raw θ; the y tick labels are hidden on purpose, and the hover shows date, label, θ and how many items the estimate is based on (`n_items`). The line is 3 px wide; plotly gets the page font (Fira Sans, bundled, see Deployment) set explicitly for axes and hover, since it doesn't inherit it.
- **x axis is `time` (POSIXct), not `date`:** the login catch-up and the refresh button often save two batches on the same day. Its labels are set explicitly (`trajectory_ticks()`): 4 dates spread evenly over the visible range, each on a full day, because plotly's own "nice" ticks often left only 2 per panel.
- **No smoothing, no uncertainty:** the line just joins the saved estimates. A lowess line was tried and visibly missed points, which read as an error; damping jumps is meant to happen in the displayed estimate itself (planned, see the dashboard redesign). Intervals belong to the detailed explanation of the current estimate, not to the trajectory.
- **Still plotly.js, not `renderPlot`:** a server-rendered image doesn't reflow on a phone, it just gets scaled down. Checked at 1366 px, 820 px (iPad) and 390 px (phone) with real device-metrics emulation, including collapsing and reopening the accordion (the charts keep their size).
- **But not plotly's R package (`plot_ly()`/`renderPlotly()`):** its R pipeline (`plotly_build`, event registration, JSON, resource paths) cost ~50 ms per panel, so opening the section took ~0.65 s, while each figure is ~7 KB. `trajectory_panel_spec()` builds the plain plotly.js spec (data, layout, config, `windows`); `trajectory_section()` puts it as `<script type="application/json" class="traj-spec">` next to an empty `div.traj-plot` (`trajectory_spec_json()` escapes `</`) and attaches plotly.js itself (`plotly_js_dependency()`, the file from the plotly package). `www/js/dashboard.js` draws a panel once it's visible (plotly needs its width): on the accordion's `show.bs.collapse` (a tick later, so the charts appear while it opens) and after re-renders. Opening now takes ~0.1 s (Nov 2026). Things plotly's R package did implicitly and the spec now sets itself: `automargin` on the axes (else the date labels are cut off), arrays for single-point traces (`I()`/`as.list()`), local wall-clock time strings for the x values (`trajectory_time()`). The section is a cached `reactive()` (`trajectory_ui`), since `dash_content` re-renders after every answer but the trajectory only changes with a new estimate.

**"Dein Lernstand" card** (top left) shows one row per learning area (a table; below 576 px each row is a two-line grid, name across the full width and the dots + level below it, since the three columns cut off the level on a phone; the table has explicit ARIA roles because a re-`display`ed table loses its semantics in some browsers, and the footer stacks note and button): a certainty indicator ("Evidenz", 3 dots) and the competency label with a segmented scale strip (`competency_scale_bar()`). Both read from the **saved snapshot** (`competency()`), including its `n_items` — not from the live responses — so the certainty always describes the label next to it. The header shows the snapshot date via `format_date_de()` (locale-independent German month names, since the Docker image has no German locale).

**Competency labels** come from `COMPETENCY_SCALE` (`constants.R`): 7 contiguous, left-closed θ intervals `[lower, upper)` (Aufbau < -1 ≤ Basis < -0.25 ≤ Solide < 0.5 ≤ Kompetent < 1 ≤ Fortgeschritten < 1.5 ≤ Versiert < 2 ≤ Souverän), each with a `color_hex`. `competency_label()` looks up via `findInterval()` on `lower`. `competency_scale_bar()` renders the label in neutral text above a strip of all 7 scale segments: those up to the student's level are filled in their `color_hex` (passed as a `--seg` CSS variable), the current one is raised, the rest stay gray. Solid-filled pills were tried first and rejected — the diverging palette's pale middle (`#FEE090`, `#ABD9E9`) looked washed out as full backgrounds next to the saturated ends. NA θ or 0 items → gray "Keine Daten". It's a package constant rather than a CSV on purpose: 7 rows, versioned with the code, testable, and no runtime file-path resolution (see the `addResourcePath()`/`system.file()` note below for why that matters here).

**Certainty dots** ("Evidenz" column, `certainty_dots()`): the underlying quantity is the probability that the true θ lies in the interval of the label shown, `label_certainty()` → `prob_in_interval(θ̂, se, lower, upper)`. For students it's simplified to three dots, with the rounded probability in the app's tooltip (`data-tip`, like the competency strip and the "Evidenz" header; no native `title`s left in the dashboard) ("Mit etwa 55 % Wahrscheinlichkeit liegt dein Stand im Bereich „Solide“"):

| P(label correct) | Dots | Wording |
|---|---|---|
| ≥ 2/3 (`CERTAINTY_HIGH`) | ●●● | Wahrscheinlich |
| 1/3 – 2/3 (`CERTAINTY_MED`) | ●●○ | Etwa so wahrscheinlich wie nicht |
| < 1/3 | ●○○ | Unsicher |

The outer labels (Aufbau, Souverän) are evaluated as `[-3, -1)` and `[2, 3]` (clipped to `THETA_RANGE`), not out to ±∞. Without that, an all-wrong or all-right start (θ̂ stuck at ±3, SE of 2.5+) put most of its probability mass into the open interval and showed 3 dots after only 4 items. This was found by simulating a student against the real item pool. With the current pool, middle labels (0.5–0.75 wide) rarely reach 3 dots; that honestly reflects the pool's measurement precision (SE ≈ 0.5 even after 20 items), not a bug.

Snapshots saved before `se` was stored fall back to item-count dots (`evidence_label()`: ≥ `EVIDENCE_HIGH` = 8 items → 3, ≥ `EVIDENCE_MED` = 3 → 2, ≥ 1 → 1) until the next update.

**"Zum Nacharbeiten" card** (below "Dein Lernstand", `exam_literature_card()` in `R/exam_literature.R`): the deterministic part of the kiwi feedback, not AI-generated. For the **weakest area** (`rank_weak_areas()`: lowest saved θ among the areas whose estimate rests on ≥ `WEAK_AREA_MIN_ITEMS` = 5 items, ties in `LEARNING_AREA_LEVELS` order; with fewer items an area looks weak by chance) one sentence (`exam_lit_lead()`), the level with its coloured segment from the strip in „Dein Lernstand“ (same `.comp-seg` classes, kept on one line). **Its wording depends on the area's level** (`WEAK_AREA_TIERS`): levels 1–2 „Am meisten Nachholbedarf hast du gerade in dem Thema …“, 3–4 „Am meisten lohnt sich Wiederholen …“, 5–7 „Du bist in deinen geübten Themen schon weit. Am ehesten vertiefen kannst du noch …“, so a strong student isn't told about a backlog. **While not every area is in the ranking yet** (never practised or too few items), levels 1–4 start with „Von den Themen, die du bearbeitet hast, …“, so the named area doesn't read as the weakest of all (5–7 already say „in deinen geübten Themen“). **With one certainty dot** (`certainty_dot_count()`, the same count as the table's dots) a second sentence follows: „Diese Einschätzung beruht noch auf wenigen Antworten. Mit ein paar Aufgaben mehr aus diesem Thema wird sie genauer.“ Certainty changes only the wording, not the ranking (an uncertainty-weighted ranking would sometimes name a different area than the one that looks worst in the table). **Areas left out for too few items but looking even weaker** are named in a grey note below (`exam_lit_excluded_note()`: „In Poweranalyse stehst du noch am Anfang: Deine bisherigen 3 Aufgaben dort deuten auf Nachholbedarf hin, sind aber noch zu wenige, um es sicher zu sagen. Ein paar Aufgaben mehr helfen.“), so a student with one bad, barely practised area knows why it isn't the one named, then one line each for the exam-relevant textbook sections („Abschnitte 17.1 – 17.8, 19.13“, followed by a link to the e-book in the university library, `EXAM_BOOK_URL`, university login) and the pandaR articles (links in a new tab), the book's citation (`EXAM_BOOK`) below. An empty line is left out; before any area qualifies, a note asks for more practice. Only the weakest area on purpose (one clear recommendation); the AI feedback is meant to take the first three of the same ranking, so both talk about the same areas. The data is **`inst/extdata/lookup_exam.csv`** (`EXAM_LOOKUP_FILE`), maintained by hand: **one row per entry**, in display order, columns `learning_area` (full name), `type` (`lehrbuch`: the sections of Eid et al. as text, e.g. „17.1 – 17.8, 19.13“; `pandar`: an article), `text` (the sections or the article title) and `url` (pandaR only). One row per entry rather than several links in one cell (tried first): nothing to parse, and each entry can get its own columns later. A CSV in the package, not a database: only read, changes a few times a semester, versioned and tested with the code (`test-exam-literature.R`: known areas and types, complete rows, pandaR URLs, every area has sections and an article). Read once per process (`exam_lookup()`). The AI feedback (part 2) gets its own, larger lookup table. **Layout of the top row:** two columns 5 : 7 from 992 px (`col-lg-5` / `col-lg-7`, the AI card wider; with 7 : 5 its text wrapped so much that it got far taller than the left column): left (`.dash-left`) „Dein Lernstand“ with this card below it, right the AI card. Both end at the same line, whichever is taller: the AI card fills its column, and this card grows to fill the rest of the left one (`flex-grow`).

**"Persönliches Feedback" card** (top right, next to "Dein Lernstand"): `output$ai_feedback`, its **own output** (a `uiOutput` placed in `dash_content`, so it isn't rebuilt from scratch with every answer), rendered by `ai_feedback_card(view, ns)` in `R/ai_feedback_card.R`, a pure function of a view list (`state`/`notice` from `ai_feedback_status()`, `running`, `feedback` from `ai_latest_feedback()`, `cfg`, `flash`). The backend is `R/ai_feedback.R` (see above). Server part in `mod_dashboard_server()`: `ai_task` (`ExtendedTask` around `ai_feedback_run()`, async), `ai_status()` (re-checked every minute during the cooldown), `ai_latest()`, `ai_version` (bumped after a run), `ai_flash` (the last click's warning, e.g. no model answered). Buttons are plain `<button>`/`<a>` with `Shiny.setInputValue` (`ai_create`, `ai_link`), not `actionButton`s. What it shows:

- **Always the "KI-generiert" badge** (legally required), and in the footer which model wrote it and when (`model_labels`), a note when a fallback model wrote it, "KI kann Fehler machen".
- **Feature off:** only the notice, no old feedback (switched off because the texts were bad must hide them too), no DB access (no `db_ai_feedback.sqlite` is created).
- **No feedback yet:** what it does and that only the levels, no name and no answers, go to the AI; then the button. **Not possible now** (no data, cooldown, daily limit): the reason instead of the button. **Running:** a disabled "Wird erstellt …" button, the old feedback dimmed (`.is-running`) or shimmer lines.
- **The model's text is escaped plain text**, never `render_md()`/HTML: a model can't inject markup. Titles and links come from the source list; a removed source reads "nicht mehr verfügbar". A click on a title is logged (`ai_log_link_click()`, only for the student's own feedback and an existing position, since the ids come from the browser).
- **"Aufgaben dazu üben"** under each recommendation (`ai_practice`): a practice queue of up to `AI_PRACTICE_ITEMS` (10) items of that recommendation's area (`area_practice_items()`: not answered yet first, then open mistakes past their time-out, then the rest; random within each group, shuffled at the end), started via the `practice_items` callback (`dashboard_queue = "ai_feedback"`), back to the dashboard when done. The area is looked up from the stored feedback, not taken from the browser. Closes the loop the feedback suggests: material, practice, new estimate, new feedback.
- **Which estimate it's based on:** the footer says "Beruht auf deinem Lernstand vom …" (`ability_computed_at`), plus "Dein Lernstand hat sich seitdem verändert." when the saved estimate is newer (`estimate_newer`). If the student has new answers not in the estimate yet and the session's update is unused, "Feedback erstellen" updates the estimate first (`will_refresh`, a note under the button says so); the feedback then matches the table next to it. "Feedback erstellen" is the main action (filled button), "Lernstand aktualisieren" the quiet secondary one.
- **Rating** (`ai_rating_block()`), below the recommendations: "War dieses Feedback hilfreich?" with two thumbs. **The thumb is saved on its click** (`ai_save_rating()`, a student who leaves right after still counts), then a form opens with the reasons for that thumb (thumbs-down: `AI_REASONS_NEGATIVE`, five statements about the feedback (understandable, focus, suggestions, motivating, tone); thumbs-up: `AI_REASONS_POSITIVE`, the same five turned positive, with their own codes; no "Sonstiges", that is what the comment is for), a comment ("Kommentar", max. `AI_COMMENT_MAX_CHARS`, the field says comments are stored). **The form saves itself and has "Absenden" too** (decided Dec 2026): each tick at once, the comment 1 s after typing stops and on leaving the field, with a brief "✓ Gespeichert", so nothing is lost if a student leaves without sending. **"Absenden" (`ai_rate_submit`) makes the rating final at once**: its click also carries the ticks and the comment (in case the comment's own save hasn't gone out), then the card shows the chosen thumb (not clickable) and the thank-you (`rate_locked`, `.is-locked`). There is no "Ändern". **An unsent rating becomes final when the session ends** (decided: it belongs to that one look at the feedback; no "sent" column needed). The server keeps the feedbacks rated in this session and not sent yet in memory (`ai_rated_here`; "Absenden" removes one) and its rating observers refuse anything else, whatever the browser sends. (Until Dec 2026: no send button, "Einklappen"/"Ändern" within the session.) **One rating per feedback and student**, updated (primary key); switching the thumb clears the reasons and comment. **"Problem melden"** under each recommendation: a small grey button next to "Aufgaben dazu üben" (`ai_report_button()`, same pattern as "Problem melden" next to "Neue Auswahl" in practice; before Dec 2026 a `<details>` link below it) that unfolds its form below them (`ai_report_form()`, `hidden`, toggled client-side via `data-report-toggle`, "Abbrechen" folds it): link broken / "Das Material gefällt mir nicht" (`materials_disliked`) and/or a comment (comment only = `other`), one per recommendation, then the button reads "Gemeldet", disabled. All writes check that the feedback is the student's (`ai_owns_feedback()`), unknown codes are dropped.
- **The form must survive while typing.** Buttons carry `data-ai-action`/`data-input`/`data-id` (`ai_rate`, `ai_rate_submit`, `ai_report`; for "Absenden" and "Melden" the listener reads the choices and the comment); the rating form's ticks and comment go to `ai_rate_reasons`/`ai_rate_comment` (delegated `change`/`input` listeners in `www/js/dashboard.js`). **Those two saves don't bump `ai_rating_version`**, so they don't re-render the card; that's why `ai_rating()` is a plain function reading the database whenever the card does render (a cached reactive would show the ticks as they were when the form opened). And the card must not re-render while someone types for other reasons either: the cooldown notice names the time it ends ("ab 18:42 Uhr", `ai_cooldown_notice()`) instead of counting down, so `ai_status()` is only re-checked once when the cooldown ends, and the card reads it through a `reactiveVal` (`ai_card_status`) that only invalidates when state or notice actually change (a countdown re-rendered the card every minute).

There is no rule-based "Empfohlene nächste Schritte" card any more (`recommend_next()` was removed): the AI feedback card plus the "Lernverhalten" section below are meant to replace it. There are no summary tiles in the top row either (removed on purpose; effort numbers live in "Lernverhalten").

**Accordion below the top row** (`bslib::accordion`, `multiple = TRUE`): "Fähigkeitsverlauf", "Dein Lernstand im Detail" and "Dein Lernverhalten", all closed by default. The last two are built by `detail_section()` / `behaviour_section()` in **`R/dashboard_details.R`** — pure functions of the user's responses (testable without a session), each card answering one question in the student's words.

**"Dein Lernstand im Detail"**: per area, the current estimate as a dot plus an interval *line* (`ESTIMATE_INTERVAL_LEVEL`) on the competency scale (`interval_strip()`), with the level names angled above and a θ axis below (`interval_axis()`), and a one-sentence reading (`interval_sentence()`, with the number of items the estimate is based on and how many of them have a preliminary difficulty). The interval is labelled „Unsicherheitsbereich (80-%-Konfidenzintervall)“, not "mit 80 % Wahrscheinlichkeit": around the MLE it's a confidence interval, and the probability wording would be a Bayesian statement. `explainer_card()` explains how the estimate is computed: four numbered steps one below the other (`.la-steps`; what counts, which answer counts, the interval, when it's recalculated) and a closing „keine Note“ sentence. **Closed by default** (the text never changes, so after one read it's noise): the „Wie wird das berechnet?“ button in the interval card's title sets the grid's `data-explain`, which shows it as a side column (`.la-grid-detail` 3 : 1 from 992 px, so the narrow text fills the card's height; the strips get narrower; below them on narrower screens, where the script scrolls to it, since it lands below all seven strips). Client-side (`www/js/dashboard.js`), remembered for the page's lifetime like the tree toggle. (Tried and rejected: a collapsed full-width bar with the steps side by side, too wide to read on a laptop; plain paragraphs.) Step 1 is worded for the Rasch model on purpose: given the items worked on, the number correct is a sufficient statistic, so *which* items were solved doesn't matter, only how hard the set worked on is. Don't go back to "wer schwierige Aufgaben löst, wird höher eingeschätzt". Still open: the certainty dots in the top card use a probability wording too (`prob_in_interval()`); that's to be decided together with the EAP version (posterior mean/SD, N(0, 1) prior) parked on branch `feature/eap-estimate`.

**"Dein Lernverhalten"** — one definition of "worked on" throughout: an item counts once **answered** (right or wrong; an unrecognized numeric answer counts as wrong); skips don't (`answered_rows()`, same rule as the estimate). Layout (`.la-grid-behaviour`), from 768 px: a narrow side column (`.la-side`) with three tiles (`behaviour_stats()`/`behaviour_tiles()`: items answered of the pool, days practised / this week, last practice day with "x von y richtig" — cumulative numbers that never go down, unlike the estimate) and the calendar, next to the coverage card; below them, each across the full width, the "Fehler nochmal üben" bar and the answer tree. Phone: stacked. The two columns stretch to the taller one and distribute their content (no gaps under shorter cards). (This combines the earlier three-column layout with the tree and the no-tree variant from `feature/behaviour-no-tree`, Nov 2026.)


- **Calendar** (`calendar_card()`, `activity_calendar_data()`): one **row** per week (≤ 16, oldest on top, weekdays across like a wall calendar), shaded by answers per day, month names on the left (`calendar_month_labels()`). Vertical on purpose: a long history grows into the side column's free height (it's stretched to the tallest column anyway) instead of needing a horizontal scrollbar. Phones have no free height (everything stacked), so CSS shows only the last `CALENDAR_PHONE_WEEKS` = 8 there (`.cal-week:nth-last-child()`, keep both in sync); that top row's month comes from a phone-only `data-alt` label.
- **Coverage** (`coverage_matrix()`/`coverage_card()`): learning area × item type, laid out like the selector; each cell's bar splits its items by their **latest** answer (zuletzt richtig / zuletzt falsch / noch offen).
- **Answer tree** (`answer_tree_stats()`/`answer_tree_card()`): a left-to-right decision tree, one column per attempt (`ANSWER_TREE_DEPTH` = 4; the column widths follow `--cols` = depth + 1, set inline by `answer_tree_view()`): root = every pool item, each node splits into richtig / falsch / nicht bearbeitet|wiederholt; empty nodes are hidden. Nodes are buttons; a click toggles its branch (`.is-open` on the `<li>`, client-side listener in `www/js/dashboard.js`, several branches can be open; all closed by default, so only the 1st attempt's column shows at first). The nodes are built as **HTML strings** (`answer_tree_item_html()`, `answer_tree_donut_html()`, one arrow SVG per card), not htmltools tags: with 16 views in the card, tag objects took about half of the dashboard's render time (measured Nov 2026; the dashboard opened in ~1.1 s, now ~0.75 s). Keep the markup in sync with the CSS/tests. Each expandable node has a donut of how it splits next; "none" nodes (nicht bearbeitet / nicht wiederholt / erster Versuch) get an all-grey one, so their column stays aligned. The root has no colour stripe (it's the pool, not a result). **Learning-area filter**: a row of chips below the direction switch (`.lt-controls`, `.lt-areas`/`.lt-area-chip`: „Alle“ plus one per area with its short label from `LEARNING_AREA_LABELS`, no `title` (the native hover label looked out of place, same for the trajectory panel titles); plain buttons with `data-lt-area`, not a Shiny input). Chips rather than a dropdown so all areas are visible at once. `answer_tree_by_area()` builds both trees for every area in the pool; all views are in the HTML (`data-view` × `data-area`, `"all"` or the area's index in `LEARNING_AREA_LEVELS`), and `www/js/dashboard.js` sets `hidden` on all but the chosen one (only forward/all is visible before it runs). Switch and filter are remembered for the page's lifetime and re-applied after a re-render. **Phones** (container ≤ 480 px) show at most 3 attempt columns: the 4th header is hidden and the 3rd attempt's nodes don't open (a 4th column only fit with sideways scrolling into empty columns). Above it a takeaway sentence (`answer_tree_takeaway()`), counted over *all* later attempts, incl. whether retries happened on a later day. On narrow cards (container query) the root column is dropped and the total shown as a line. **Toggle** „Ab 1. Versuch“ / „Ab letztem Versuch“ (`.lt-switch`): `answer_tree_stats(direction = "backward")` reads each item from its latest answer back (columns Letzter / Vorletzter / Drittletzter, "none" = „erster Versuch“), so it shows learned-after-a-mistake and right-then-wrong (regressed) items, and its first column matches the coverage card and „Offene Fehler“; its takeaway is `answer_tree_takeaway_latest()` (`$latest`). The backward tree is **mirrored** (root on the right, `direction: rtl` on its `.lt-tree`, node contents back to ltr), so time runs left to right in both views; that's why the connector CSS uses logical properties (`inset-inline-start`, `padding-inline-start`), so keep it that way. Only the outside is mirrored (colour stripe right, arrow left); inside, the donut and the **left-aligned** text are as in the forward view. The forward view is the default. Both views are in the HTML (`answer_tree_view()`), the card's `data-view` picks one; the switch is client-side (`www/js/dashboard.js`), remembered for the page's lifetime and re-applied after a re-render (`shiny:value`).
- **"Fehler nochmal üben"** (formerly "Offene Fehler"; `open_items()`, `retry_eligible()`, `open_items_panel()`, `.oi-hero`): a full-width bar between the columns and the tree, since retrying mistakes is the section's main action: the open count big (in the "wrong" colour; the "correct" colour with none open), a sentence why retrying pays off, "Schon ausgebessert" (`fixed_mistakes()`: latest answer right after an earlier mistake) and the retry button (right from 1200 px, below the text from 768 px). Open mistakes are items whose **latest** answer is wrong, including ones answered right before and wrong later (same set as the coverage card's "zuletzt falsch" and as what the estimate counts as wrong); the button starts a practice queue of up to `RETRY_MAX_ITEMS` of those past their time-out (`RETRY_MIN_DAYS`), via the `retry_items` callback (see `dashboard_queue` above). These answers count like any other, also for the estimate (decided deliberately; `practice_mode` keeps them distinguishable for analyses). **No per-item list or solution lookup** on purpose: looking up an answer right before retrying it would defeat the retry.
- **Explanations follow one rule:** (i) (`info_tip()`, `.la-info`) = a short reading hint in a tooltip (what am I looking at here?), next to a card title or control; „Wie wird das berechnet?“ = the method, too long for a tooltip, opened in place (only „Lernstand im Detail“ so far). Both look the same (grey (i) icon right after the title; the explainer's has a label, `.la-info-text`), so they read as „hint“ and „detailed explanation“, not as two systems. Long method texts stay next to what they explain rather than moving to the FAQ; the FAQ entry „Wie wird mein Lernstand berechnet?“ points to the explainer. **Tooltips:** any element with `data-tip` gets a shared tooltip from one script, `www/js/tooltips.js` (mouse hover, keyboard focus, tap on touch screens; fixed-positioned so no card or scroll container can clip it; follows its element on scroll). Calendar days and coverage cells use it (with `tabindex="-1"`, so a tap focuses them without adding Tab stops), and the (i) buttons next to card titles (`info_tip()`) hold the explanations that would otherwise take a line each. Prefer this over native `title`s (late, OS-styled, invisible on touch).
- Clicks in this section are plain buttons sending `Shiny.setInputValue()` events (`retry_open`), not `actionButton()`s — the section re-renders after every answer (resend-`0` quirk, see `item_id_badge()`).

---

## Databases

Six SQLite files, location controlled by the `TIGER_DB_DIR` environment variable:

### `db_item.sqlite` — item pool (read-only at runtime)

Table: `item_db`

| Column | Type | Description |
|---|---|---|
| `id_item` | integer | Primary key |
| `learning_area` | text | Must be one of `LEARNING_AREA_LEVELS` |
| `type_item` | text | `"content"` or `"coding"` |
| `bloom_taxonomy` | text | `"knowledge"`, `"comprehension"`, or `"application"` |
| `stimulus_text` | text | Markdown + LaTeX preamble (nullable) |
| `stimulus_image` | text | Path like `www/img_item/foo.png` (stripped to `img_item/foo.png` at load) |
| `answeroption_01`…`answeroption_06` | text | Answer choices — real options only; skipping is the app's skip button, not a stored option (MC items used to end in "Frage überspringen." / `www/skip.png`, since removed from the pool). For numeric (`answer_mode = "num"`) rows, these are distractor *values* as numeric strings (e.g. `"4.5"`) — reused rather than adding a parallel set of columns |
| `if_answeroption_01`…`if_answeroption_06` | text | Per-answer feedback text (Markdown + LaTeX); same reuse for numeric distractor feedback |
| `lower_answeroption_01`…`lower_answeroption_06` | real | Numeric only: inclusive lower bound of the range that matches this option. See "Numeric item rules" below |
| `upper_answeroption_01`…`upper_answeroption_06` | real | Numeric only: inclusive upper bound. See "Numeric item rules" below |
| `answer_correct` | text | 1-based index of the correct option. Numeric items may list several, `;`-separated (e.g. `"1;3"`); MC items always exactly one |
| `type_answer` | text | `"text"` or `"image"` — MC only, not read for numeric rows |
| `answer_mode` | text | `"mc"` or `"num"` — controls whether `mod_practice.R`/`mod_inspect.R` dispatch to the MC or numeric rendering path. **Not** the same as `type_item` (`"content"`/`"coding"`), which is an orthogonal axis — the two are easy to confuse by name |
| `irt_discr` | real | IRT discrimination parameter *a* — unused since the switch to 1PL |
| `irt_diff` | real | IRT difficulty parameter *b*. Items without one are practised normally but don't count towards the estimate |
| `irt_provisional` | integer | Optional. `1` = `irt_diff` is only preliminary (a new item without enough answers yet; set at build time, see "Item DB format" under Commands: `0` once the calibration covers the item); `0`/NULL = calibrated from data. The app only counts these items, for students: „Dein Lernstand im Detail“ says „12 Aufgaben, davon 4 mit vorläufiger Schwierigkeit“, the FAQ explains it. A pool without the column works unchanged (everything counts as calibrated); `dev/check_deploy_dbs.R` reports the number |

#### Numeric item rules (`answer_mode = "num"`)

> Implemented by `evaluate_numeric_answer()`/`get_numeric_options()` in `R/utils.R`; older pools without these columns read them as NA (exact match). Item **validation** (rules 2–5) is deliberately **not** done in this app — it lives in the separate item-authoring package **`tigertools`** (`../tigertools`, github.com/jlschnatz/tigertools: `create(answer_mode = "num")` template, `validate_item()`, `push()`), which enforces these same rules — keep the two in sync when a rule changes. At runtime the app never rejects an item: an invalid half-set range is treated as exact match, and overlapping ranges resolve to the lowest-numbered option.

Each answer option `0X` of a numeric item is described by four columns: its value `answeroption_0X`, its range `lower_answeroption_0X`/`upper_answeroption_0X`, and its feedback `if_answeroption_0X`. The item's `answer_correct` says which options are correct.

1. **Both bounds empty (NA)** → exact match only (typed value must equal the option's value). Intended for integer results (counts, df, …).
2. **Both bounds set** → the option matches iff `lower ≤ typed ≤ upper` (inclusive). The range must contain the option's own value; asymmetric ranges are allowed (e.g. `2.58`–`2.59` for 2.5820 to cover both truncating and rounding).
3. **Exactly one bound set** → invalid item.
4. **Ranges of different options within one item must not overlap** (an exact-match option counts as the point range `[value, value]`). So every typed value matches at most one option — no "closest wins" tie-breaking.
5. **`answer_correct`** lists 1-based option indices separated by `;` (no spaces needed; indices only, never values — so no clash with decimal commas). Every index must point to a non-empty option; a numeric item needs ≥ 1 correct index. Each correct option has its own feedback, so e.g. "n − 1" vs. "n" variance can both be correct with different explanations.
6. A typed value that matches no option's range → `"unmatched"` ("Antwort nicht erkannt", **scored as wrong**, shown in the "wrong" color); matches a correct option → `"correct"`; matches any other option → `"incorrect"` with that option's feedback.
7. **MC items** (`answer_mode = "mc"`): all `lower_`/`upper_` columns stay NA and are ignored; `answer_correct` is exactly one index.

Example (*"Varianz von 2, 4, 6, 8, auf zwei Nachkommastellen"*, `answer_correct = "1;2"`):

| # | `answeroption` | `lower` | `upper` | correct | feedback (abridged) |
|---|---|---|---|---|---|
| 01 | `6.67` | 6.66 | 6.67 | ✓ | Stichprobenvarianz (n − 1) |
| 02 | `5` | 5 | 5 | ✓ | Populationsvarianz (n) |
| 03 | `20` | – | – | ✗ | Quadratsumme, nicht geteilt |
| 04 | `2.58` | 2.58 | 2.59 | ✗ | Standardabweichung statt Varianz |

### `db_user.sqlite` — response log (read-write at runtime)

One table per user, named by `id_user`. Each row is one response:

| Column | Type | Description |
|---|---|---|
| `id_user` | text | Username |
| `id_session` | text | Shiny session token |
| `id_date` | integer | `as.integer(Sys.Date())` |
| `id_datetime` | integer | `as.integer(Sys.time())` — used for ordering |
| `id_item` | integer | Foreign key to `db_item.sqlite` |
| `learning_area` | text | Denormalized from item (for fast dashboard queries) |
| `selected_option` | integer | 1-based index of chosen answer/matched distractor. `NA` for a skipped or unmatched-numeric response. **Legacy:** MC skips recorded before the skip button hold the index of the former skip option here instead of `NA` — always use `skipped`, never `selected_option`, to detect skips |
| `answer_correct` | text | The item's `answer_correct` at answer time, as-is (`"2"`, or `"1;3"` for a multi-correct numeric item) — denormalized, not used for scoring (`bool_correct` is). Tables created before multi-correct items declare this column INTEGER; `db_get_userdata()` reads it with `CAST(... AS TEXT)` so a `"1;3"` row isn't coerced to `1` |
| `bool_correct` | logical | `TRUE`/`FALSE`/`NA` (`NA` = skipped, excluded from IRT scoring). An unmatched numeric answer is `FALSE` (wrong). **Legacy:** rows written before that rule have `NA` for unmatched answers too; `db_get_userdata()` reads those as `FALSE` (not skipped + `typed_value` set) |
| `skipped` | logical | `TRUE` if the skip button was clicked (MC or numeric; legacy MC rows: the old skip option was selected). The authoritative skip flag — the dashboard counts it |
| `practice_mode` | text | `"standard"` (a queue from the selector), `"retry"` (the dashboard's "Fehler nochmal üben") or `"ai_feedback"` ("Aufgaben dazu üben" under an AI recommendation). Metadata for analyses (who uses the retry, how successful are retries, do students practise after a recommendation); scoring treats them all the same. Added via the same auto-migrate-on-write, so older tables gain it on their next write and their older rows read as `NA` (= standard) |
| `typed_value` | real | Numeric items only; `NA` for MC rows. The raw number the student typed, preserved even when it didn't match any distractor — otherwise that signal would be unrecoverable once discarded, and it's useful input for the kiwi project's item-generation/feedback work later. Added via `db_write_response()`'s auto-migrate-on-write (see `R/db.R` above), so pre-existing per-user tables don't need a manual migration |

### `db_ability.sqlite` — persisted ability (θ) snapshots (read-write at runtime)

One table per user, named by `id_user`. Each row is one learning area's estimate from one update (see `R/mod_dashboard.R` above for when updates are written, and which areas get a row):

| Column | Type | Description |
|---|---|---|
| `id_user` | text | Username |
| `id_session` | text | Shiny session token that triggered this batch |
| `computed_at` | integer | `as.integer(Sys.time())` at compute time — shared by every row of one update; an area's current estimate is its row with the max `computed_at` (`latest_ability()`), and the overall max is used to detect whether newer answers exist (`ability_needs_update()`) |
| `learning_area` | text | One of `LEARNING_AREA_LEVELS` — an update writes only the areas practised since the previous update (older tables: all 7 per batch, `theta` `NA` for areas without data) |
| `theta` | real | Estimated ability, or `NA` if the area had no usable data in that batch |
| `se` | real | Standard error of `theta` (`sem_1pl()`), or `NA`. Added later: tables created before it get the column on their next write, and their older rows keep `NULL` |
| `n_items` | integer | Number of items (latest-attempt-deduped) feeding that area's estimate |
| `n_provisional` | integer | How many of those had only a preliminary difficulty (`irt_provisional`). Added later like `se`: older rows read as NA and the sentence then just leaves it out |

### `db_ai_feedback.sqlite` — AI feedback (read-write at runtime)

Called `db_feedback.sqlite` until Dec 2026, renamed when the item reports got their own database (`db_item_feedback.sqlite`); the server never had the old name.

Shared tables with an `id_user` column (not one table per user), created on first use (`AI_DB_SCHEMA`, `ai_db()`):

| Table | One row per | Columns (besides `id_feedback`/`id_user`) |
|---|---|---|
| `feedback` | generated feedback | `id_session`, `created_at`, `ability_computed_at` (the snapshot it's based on), `model`, `used_fallback`, `format_ok`, `prompt_version` (MD5 prefix of the system prompt as sent, `ai_prompt_version()`; its text is in `prompt`), `summary`, `user_prompt` (what was sent: levels, focus topics, sources; no user id), `duration_seconds` (click to answer, all models) |
| `recommendation` | recommendation of a feedback | `position`, `topic`, `resource_id`, `text`. Title and link are looked up in the **current** source list when shown (NA if removed since) |
| `api_call` | call to the API, successful or not | `created_at`, `model`, `outcome` (`ok`, `format`, `invalid`, `rate_limit`, `timeout`, `connection`, `unavailable`), `message`, `duration_seconds`, `input_tokens`, `output_tokens`, `cached_tokens`, `reasoning_tokens` (if reported), `finish_reason` (`length` = hit `max_tokens`), `response_model`, `response_id`; `id_feedback` set on the call whose answer was used. Also the source for blocking and the daily limit (replaces the prototype's `error_log`) |
| `rating` | feedback and student (primary key, updated, not appended) | `helpful` (1/0), `comment`, `created_at`, `updated_at` |
| `rating_reason` | reason ticked with a rating | `reason_code` (stable codes, not the German labels) |
| `recommendation_report` | problem reported for one recommendation | `position`, `created_at`, `reason_code`, `comment` |
| `link_click` | click on a recommended source | `position`, `created_at` |
| `prompt` | system prompt version | `version` (primary key), `text` (as sent, evidence words filled in), `first_used_at`. Written once per version with the first feedback that uses it; the MD5 prefix alone can't tell what a version said. Versions from before this table (Nov 2026, local tests only) have no text |

All four are written by the card (rating, "Problem melden", link clicks). `dev/ai_feedback_report.R` summarises all of it (read-only, no usernames). The privacy page and the FAQ list all of this (and what goes to the API); keep them in sync with these tables.

### `db_item_feedback.sqlite` — problems reported on single items (read-write at runtime)

Created on first use (`ITEM_REPORT_SCHEMA`, `item_report_db()` in `R/item_report.R`), so the item pool stays read-only. Shared tables with an `id_user` column:

| Table | One row per | Columns |
|---|---|---|
| `item_report` | report ("Problem melden" in practice) | `id_report`, `id_user`, `id_session`, `id_item`, `created_at`, `result` (how the attempt came out: `correct`/`incorrect`/`unmatched`/`skip`; the answer itself is in `db_user.sqlite`), `comment` (NA if none) |
| `item_report_reason` | reason ticked with a report | `id_report`, `reason_code` (`ITEM_REPORT_REASONS` names). A report with only a comment has none |

Summarised by `dev/item_feedback_report.R` (read-only, no usernames). The FAQ and the privacy page list what it stores.

### `db_credentials.sqlite` — authentication

Table: `credentials_db` — columns `user_name` and `password_hashed` (sodium-hashed). Managed outside the app; passed to `shinyauthr::loginServer()`.

---

## UI conventions

### CSS (`inst/app/www/css/app.css`)

**Type scale: one size and weight per level of the hierarchy**, defined once as tokens in `:root` at the top of `app.css` and used everywhere via `var()`: `--fs-page` 1.5 rem (home greeting, FAQ title), `--fs-title` 1 rem (every `.card-header`, overriding bslib's 0.9 rem, and the dashboard's accordion sections), `--fs-body` 1 rem, `--fs-sub` 0.95 rem (cards inside sections, trajectory panel titles, FAQ topics and questions), `--fs-text` 0.95 rem (running text in compact contexts: FAQ answers, feedback), `--fs-label` 0.875 rem (row labels such as the area names in every list, small headings; semibold), `--fs-secondary` 0.875 rem (notes, hints, chips), `--fs-small` 0.8, `--fs-tiny` 0.75, `--fs-micro` 0.65, key numbers `--fs-num-sm/md/lg/xl` (1.1 / 1.4 / 1.6 / 1.9 rem); weights `--fw-regular/semibold/bold` (400 / 600 / 700; `b`/`strong` are bold, Bootstrap's `bolder` computed to 900). Levels may share a value but keep separate names, so one can change without the other. **No plain sizes or weights in `app.css`**: `tests/testthat/test-css.R` fails on any literal `font-size` (rem/px) or text `font-weight` outside `:root` (the only exception is Font Awesome's `900`, which selects its solid icons), and checks that every token used is defined. For new UI pick the level, not a number. Before (Nov 2026): 23 different sizes, e.g. card headers 16.8 px in Üben but 14.4 px in Fortschritt, area names 15.2 / 14 / 12.8 px depending on the view. Introducing the tokens changed nothing visible (computed styles of 242 elements compared) except the „Dein Lernstand“ table headers, 500 → 600.

**Spacing scale**, same idea, tokens in the same `:root` block: `--pad-card` 1 rem (inside every card and accordion section: set on `.card` via Bootstrap's `--bs-card-spacer-x/y` / `--bs-card-cap-padding-x` and on `.accordion`; the feedback card; the practice card's grey answer section bleeds by it), `--pad-inner` 0.75 rem (cards within a card or section: `.la-card`, `.traj-panel`), `--gap-card` 1 rem (between cards, below a `.page-intro` title), `--gap-inner` 0.75 rem (between cards within a section: `.la-grid`, `.la-side`, `.traj-grid`). Don't put `p-3`/`p-4` on card bodies. `test-css.R` checks the containers use the tokens. Before (Nov 2026): welcome card 24 px, other cards 16 px, the dashboard's nested cards 8–14 px, accordions 20 px at the sides. Component-internal padding (chips, buttons, tiles) is not on the scale.

Key CSS variables (defined on `:root`):
- `--tiger-primary: #006290` (= `PRIMARY_COLOR`)
- `--tiger-correct: #00618f`
- `--tiger-incorrect: #D81B60`
- `--tiger-skip: #FFA000`
- `--anim-dur: 0.35s`

Key CSS classes to be aware of when changing layout:

| Class | Purpose |
|---|---|
| `.main-content` | Centers the content of every tab at `max-width: 1400px` (2 rem side padding); `.dashboard-wrap` uses the same width and padding, so the content edges stay put when switching tabs (before: 1100 px for home/FAQ, 1400 for Üben, full width for Fortschritt). Running text: `.faq-answer` limited to 80ch; the home page's three steps (`.home-steps`) sit side by side from 992 px instead (a text limit there left the card's right half empty) |
| `.dashboard-wrap` | Dashboard container, same `max-width: 1400px` and side padding as `.main-content` |
| `.login-page` / `.login-card` / `.login-card-header` / `.login-card-body` | Login page layout |
| `.reg-error` / `.reg-success` | Registration feedback message styling (`mod_register.R`'s `reg_msg()`) |
| `.home-steps` / `.home-step` / `.home-step-num` | Home panel numbered steps layout |
| `.sel-area-row` / `.sel-area-label` / `.sel-chip-group` | Selector's per-learning-area row layout |
| `.sel-chip-wrap` / `.sel-chip-input` / `.sel-chip` / `.sel-chip-header` | Pill-toggle chip: hidden checkbox + styled label, sibling `:checked` selector drives active state |
| `.sel-chip-count` / `.sel-chip-badge` | In-chip item count / floating "N neu" badge |
| `.sel-stepper-btn` / `.sel-count-value` / `.sel-preset-btn` / `.sel-count-group` | Item-count stepper (−/+) and preset pills (5/10/20/Alle), two groups in one row |
| `.sel-layout` / `.sel-main` / `.sel-side` / `.sel-choice` | Selector layout: area list left, sticky side column („Deine Auswahl“, direct lookup) right from 1200 px |
| `.sel-footer` | „Starten“ (full width) in „Deine Auswahl“ |
| `.sel-direct-row` | Direct-ID-lookup card's input row below the selector; a Bootstrap `.input-group` |
| `.practice-item-id` | Item ID badge — practice progress bar and inspect header |
| `.practice-item-id-btn` / `.is-copied` | Clickable variant built by `item_id_badge()`; `.is-copied` is the transient post-copy state applied by the client-only success listener in `www/js/practice.js` |
| `.practice-layout` / `.practice-stimulus-col` / `.practice-answers-inner` / `.practice-card` | Practice card: two columns from 992 px (stimulus left and top-aligned, options right and centred, the shorter one sticky), stacked below |
| `.practice-feedback` | Feedback card after the check, full width below the practice card |
| `.practice-actions-bar` / `.practice-actions` | Button row below the practice card ("Neue Auswahl" left, skip / check / next right), sticky at the bottom from 992 px |
| `.practice-answers-section` | Gray tinted answers area: below the stimulus, or its right column from 992 px |
| `.answer-option` | Per-answer radio row; hover suppressed post-check via `:has(input:disabled)` |
| `.answer-option.is-static` | Non-interactive variant used by `mod_inspect.R` — kills hover affordance only, must **not** set `background-color` in the base state or it silently overrides `.correct_answer_txt`/`.incorrect_answer_txt` (equal-or-higher specificity beats source order) |
| `.radio-result-correct/incorrect/skip` | Post-check radio fill color (requires `!important`) |
| `.numeric-answer-card` / `.numeric-answer-label` / `.numeric-answer-input` / `.numeric-answer-hint` | Numeric item's pre-check answer widget — a bordered "answer card" purpose-built for a single field, not borrowed MC list-row styling |
| `.numeric-result-correct/incorrect/skip` | Post-check border color on the (disabled, still-visible) numeric input — numeric counterpart of `.radio-result-*`; an unmatched value gets `incorrect` (it counts as wrong) |
| `.feedback-card` | Per-answer feedback block with colored left border and shadow |
| `.practice-actions-left` / `.practice-report-btn` / `.item-report-panel` / `.item-report-form` / `.item-report-title` / `.item-report-label` / `.item-report-hint` / `.item-report-empty` / `.item-report-buttons` | "Problem melden" in practice: the left button group ("Neue Auswahl", "Problem melden"), the button (fades with the item's other buttons), the form unfolding above the button row (`item_report_form()`; `scroll-margin` keeps it clear of the sticky row) and its hint when nothing is filled in |
| `.is-zoomable` / `.answer-img-wrap` / `.img-zoom-btn` / `.img-zoom` / `.img-zoom-close` | Image zoom: clickable stimulus image, answer image's magnifier button, the enlarged-image dialog |
| `.code-block` / `.is-r` / `.is-output` / `.code-block-head` / `.code-lang` / `.code-copy-btn` / `.hl.*` | Code blocks in item texts (`format_code_blocks()`): header bar with R/Ausgabe label and copy button, highr's highlighting classes |
| `.la-grid` / `.la-grid-behaviour` / `.la-side` / `.la-card` / `.la-card-title` / `.la-note` / `.la-info` | Dashboard bottom sections: card grids (equal-height columns in "Lernverhalten"), cards, notes, the (i) tooltip button |
| `.la-tiles` / `.la-tile` | "Lernverhalten" key-number tiles (rows in the side column on wide screens, three across on phones) |
| `.ivl-*` | "Lernstand im Detail": interval strips, level/θ axes, legend |
| `.la-explainer` / `.la-steps` / `.la-step*` / `.ivl-explain-btn` (+ `.la-info-text`) | "Wie wird dein Lernstand berechnet?": side column with four numbered steps, opened by the button in the interval card (`data-explain` on `.la-grid-detail`) |
| `.cal-*` | Activity calendar |
| `.cov-*` | Coverage matrix (area × type), bars split richtig/falsch/offen |
| `.lt-*` | Answer tree: nodes, connectors (pure CSS on `ul`/`li`), donuts, `.is-open` branches, `.lt-controls` (direction switch + `.lt-area-chip` filter), container query for narrow cards |
| `.oi-*` / `.oi-hero` | "Fehler nochmal üben" bar |
| `.faq-topic` / `.faq-accordion` / `.faq-answer` | FAQ tab: one titled accordion per topic |
| `.tiger-tip` | The shared tooltip label created by `www/js/tooltips.js` |
| `.dashboard-comp-table` | "Dein Lernstand" table in dashboard |
| `.comp-area` / `.comp-level` / `.comp-level-label` | Area-name cell / competency label + scale strip wrapper in that table (`.is-empty` = no data) |
| `.comp-scale` / `.comp-seg` / `.is-filled` / `.is-current` | Segmented competency scale strip; filled color comes from the `--seg` inline CSS variable |
| `.ev-dots` / `.ev-dot` / `.is-filled` | Evidence (certainty) dot indicator |
| `#refresh_ability` (button id) / `.comp-refresh` / `.comp-refresh-wrap` / `.comp-head-meta` | "Lernstand aktualisieren" in the header of "Dein Lernstand", next to the date — disabled via `actionButton(disabled = !can_refresh)` (not `shinyjs::disable`) in the `renderUI`; the reason is the wrapper's `data-tip` (a disabled button gets no hover events) |
| `.ai-feedback-card` (`.is-running`) / `.ai-feedback-badge` / `.ai-feedback-skeleton` / `.ai-skel-line` / `.ai-fb-*` | "Persönliches Feedback" card: "KI-generiert" badge, shimmer lines while the first one is written, summary (`.ai-fb-summary`), numbered recommendations (`.ai-fb-recs`/`.ai-fb-rec`, topic, title, tip), "Aufgaben dazu üben" and "Problem melden" in one row (`.ai-fb-rec-actions`, `.ai-fb-practice`, `.ai-fb-report-btn`), the report's folded form (`.ai-fb-report-panel`, `.ai-fb-report-buttons`), the rating (`.ai-fb-rate`, no line above it, `.ai-fb-thumb`/`.is-on`, `.ai-fb-form`, `.ai-fb-label`, `.ai-fb-hint`, `.ai-fb-submit`, `.ai-fb-thanks`), the last click's message (`.ai-fb-flash`), footer (`.ai-fb-meta`, `.ai-fb-btn`, `.ai-fb-wait`) |

### Resource paths

Static files are served via Shiny's **built-in `www/` auto-serving convention** — `inst/app/www/<subdir>/*` is automatically available at `/<subdir>/*` for any app directory Shiny runs (`shiny::runApp("inst/app")` in dev, or the installed package dir via `run_app()`), with zero configuration:

| Prefix | Filesystem location | Content |
|---|---|---|
| `logo` | `inst/app/www/logo/` | The tigeR logo as SVG: `tiger_logo.svg` (Goethe blue, also the favicon and in `README.md`) and `tiger_logo_white.svg` (same paths, white fill: navbar and login card, both on `PRIMARY_COLOR`). `favicon.png` is rendered from the blue SVG for browsers without SVG favicons and iOS (`rsvg-convert -w 164`, padded to 180 × 180 with ImageMagick). Replaced the old `img_app/` PNGs (hex logo), Nov 2026 |
| `img_item` | `<DB folder>/img_item/` (**not** in the package) | Item stimulus and answer images, registered by `add_item_image_path()` |
| `css` | `inst/app/www/css/` | `app.css` |
| `katex` | `inst/app/www/katex/` | KaTeX's stylesheet and fonts for the formulas rendered on the server (`render_math()`), linked in `ui.R` |
| `js` | `inst/app/www/js/` | The page scripts, plain browser JS (no build step), linked in `ui.R` with `css_href()` cache-busting: `practice.js` (revealing a new item in one step, marking the MC result, item-ID badge confirmation, code blocks' copy button, image zoom, scrolling to the feedback), `dashboard.js` (answer tree, trajectory panels and time window, explainer), `tooltips.js` (`data-tip`). They used to be one long inline `tags$script()` in `ui.R` |

`inst/app/app.R` previously called `shiny::addResourcePath()` with `system.file(...)` to register these explicitly — this was removed because it was both redundant with the built-in convention *and* fragile: `system.file()` only resolves correctly if the package is genuinely installed or `pkgload` is present (which isn't in `rv.lock`/`DESCRIPTION`), so on some setups it silently returned `""` and **overrode** the working default with a broken one, causing missing CSS/images for contributors without `pkgload` in a personal library. **Do not re-add `addResourcePath()` for the `www/` prefixes** — the auto-serving convention already covers them and doesn't depend on how the package was loaded. The one exception is `img_item`: its folder is outside the package, in the DB folder, and its path comes from `TIGER_DB_DIR` (absolute), not from `system.file()`, so the problem above doesn't apply.

`app.css` is linked as `css/app.css?v=<mtime>` via `css_href()` (`R/utils.R`), because browsers otherwise keep a stale cached copy after CSS changes, and new markup then renders unstyled (hit once: new dashboard scale segments showed up without colour). It relies on `runApp()` setting the working directory to the app dir, which is true for both `dev/run.R` and `run_app()`.

---

## Deployment

**Step-by-step guide (release steps, local test, open questions for the admin, troubleshooting): `deploy/DEPLOYMENT.md`.** Keep it in sync with the sections below.

### Build process

The image is built on the server, by the server itself: an empty `rebuild.txt` uploaded into `deploy-sd/` (as the last file) starts `docker build`; the server deletes `rebuild.txt` and writes a live log file there (`deploy/DEPLOYMENT.md`, step 4). There's no shell access for us, only SFTP. Run once per release from the project root:

```bash
rv run deploy/build.R
```

It writes the build folder **`../upload/deploy-sd/`, outside the repo** (another one as argument; it refuses any folder inside the repo): `Dockerfile` (generated, don't edit by hand), `rv.lock`, `rproject.toml`, the `shinytigeR_*.tar.gz` tarball and a `README.md` describing the build (`docker build -t shinytiger .`, **without** `--no-cache`; what the server's automatic build runs). System packages come from the Posit PPM sysreqs API for Ubuntu 24.04 (the base image's release, keep `UBUNTU` in sync with `R_IMAGE` in `build.R`). `NAMESPACE` is regenerated only if `roxygen2` is installed, otherwise the committed one is used. To test locally on Apple Silicon: `docker build --platform linux/amd64 -t shinytiger ../upload/deploy-sd`. **The upload folder mirrors the server** (Dec 2026; before, `build.R` wrote into `deploy/` and the generated files were committed): `../upload/deploy-sd/` → `shinyapps/shinytigeR/deploy-sd/`, `../upload/shinytigeR-DB/` → `shinyapps/shinytigeR-DB/` (only what goes onto the server: AI files, `llm_key.txt`, a new item pool, `reg_code.txt`; never the databases the app writes). Outside the repo because it holds the API key.

### Dockerfile structure

**One image, no separate base image.** `rocker/r-ver:4.6.1`, `rv` pinned (`RV_VERSION`), `rv sync --locked` from `rv.lock`, then `R CMD INSTALL` of the tarball. The package layer comes before the tarball is copied in, so Docker's layer cache reuses it until `rv.lock` changes and a new app version rebuilds in seconds. The old setup (`shinytiger:base` + app image) went stale unnoticed: R 4.3.0 on the server while its Dockerfile said 4.5.2, and `remotes::install_local()` then compiled the missing packages from CRAN at build time, unpinned. Also set:

- `TZ=Europe/Berlin`: dates shown to students (calendar, retry time-out) use the local day.
- `R_USER_CACHE_DIR=/tmp/R-cache`: bslib/sass compile the theme at startup and cache it (the old image's `CMD` set `sass.cache=FALSE` as a workaround).
- `HOME=/tmp`: the user has no home directory (`--no-create-home`), and `tools::R_user_dir()` (used by sass for its cache dir) runs `normalizePath("~")` even when `R_USER_CACHE_DIR` is set, which logged two warnings per session.
- **The user block at the end is verbatim from the server admin's Dockerfile**, which the admin said is partly required by the server: `chmod o+x /root; addgroup --gid 1003 beitner; adduser --shell /bin/false --no-create-home --uid 1002 --gecos ... beitner`, then `VOLUME`, `WORKDIR /opt/shinyapp`, `EXPOSE 3838`, `USER beitner`. Don't "clean it up"; ask the admin first. `TIGER_DB_DIR=/opt/shinyapp` is set just before it.

Two things the first local image test (`linux/amd64`, real server data mounted) caught, keep them:
- **`inst/app/app.R` calls `shinytigeR::app_ui()` / `shinytigeR::app_server`**, qualified. The `CMD` runs `shinytigeR::run_app()`, which loads the namespace without attaching it, so bare names crashed at startup with "object 'app_server' not found". Dev never noticed because `load_all()` attaches.
- **The CRAN repository in `rproject.toml` has `force_source = true`.** On Linux, rv looks for binaries under `__linux__/<release>/` in every repository, which only PPM serves; on `cran.r-project.org` that index doesn't exist and `rv sync` failed. All packages in `rv.lock` come from PPM anyway (binaries, about 3 minutes under emulation); CRAN stays a source-only fallback.

**No runtime downloads:** the fonts (Fira Sans / Fira Mono, OFL) are bundled in `inst/app/www/fonts/` with `@font-face` rules in `css/fonts.css`, not `bslib::font_google()`, which downloads them when the app starts (silently falls back without internet) and would send students' browsers to Google (GDPR). Only the latin, latin-ext and greek subsets (θ). The same goes for the math: formulas are rendered on the server with KaTeX, its stylesheet and fonts are bundled (`inst/app/www/katex/`, 0.16.9 from npm, MIT with its `LICENSE`); until Nov 2026 MathJax 2 came from `mathjax.rstudio.com` via `shiny::withMathJax()`.

### ShinyProxy

The admin's ShinyProxy config is unchanged from the old app (image `shinytiger`, port 3838, DB folder mounted at `/opt/shinyapp`); we don't have its `application.yml`.

**Hand out `https://tiger.uni-frankfurt.de/app_direct/shinytigeR/`, not `/app/shinytigeR`.** The latter is ShinyProxy's (2.x) wrapper page with the app in an iframe, and its template has no viewport meta tag: phones lay it out ~980 px wide, so none of the app's narrow-screen CSS ever applies (the app's own viewport tag is ignored inside an iframe). Not a CSS bug, don't chase it in `app.css`. Details and the admin question: `deploy/DEPLOYMENT.md`, "Which URL to hand out". The DB folder (`shinyapps/shinytigeR-DB/` on the server, uploaded by SFTP) holds:
- `db_item.sqlite` (built with `make` in `item_database/`, see "Item DB format" under Commands), `db_user.sqlite`, `db_credentials.sqlite`
- `db_ability.sqlite`: must exist (even as an empty file) in case single files are bind-mounted
- `img_item/`: the item images (every image `db_item.sqlite` refers to). This relies on the whole folder being mounted, not single files; very likely already the case (the old app's SQLite writes needed a writable folder), still to confirm with the admin
- `reg_code.txt`: the semester code (first non-empty line). `read_secret()` (`R/utils.R`) prefers the env var **`TIGER_REG_CODE`** if ShinyProxy's `container-env` sets it, else reads this file on every registration attempt, so it can be changed by SFTP without the admin or a rebuild. Never under `www/` (served to browsers), never in the image. The LLM API key uses the same helper (`TIGER_LLM_KEY`, else `llm_key.txt`); on the server it's `llm_key.txt` (`-rw-------`, see `deploy/DEPLOYMENT.md`, step 3), which the admin confirmed (Dec 2026), along with the container reaching LiteLLM.
- `ai_config.json`, `ai_system_prompt.txt`, `ai_lookup.csv` (AI feedback, optional: without the config the feature is off; `db_ai_feedback.sqlite` is created by the app). See `deploy/DEPLOYMENT.md`, step 2
- `db_item_feedback.sqlite` (item problem reports) is created by the app too; don't upload one, the deploy check warns

The folder itself must be writable for uid 1002, not just the files: SQLite (WAL mode) writes `-wal`/`-shm` files next to the databases.

**Before uploading, check the folder:** `rv run dev/check_deploy_dbs.R --upload` (read-only) checks `../upload/shinytigeR-DB/` and fails if a database the app writes (`db_user`, `db_credentials`, `db_ability`, the two feedback DBs) is in it, since it would overwrite the server's; `db_item.sqlite` and `reg_code.txt` are optional there. Without `--upload` (default `../db`) it checks a complete DB folder: files present, item DB in the current format, no dev sample items (90001–90004), every item image (stimulus and answer options) present in `img_item/`, accounts count, the inputs the pool was built from (`build_info`, written by `tigertools::build_release()`), and the AI feedback: `ai_config.json` readable with models, `ai_system_prompt.txt` present and mentioning what the code relies on, no unknown keys (catches renamed ones like `cooldown_hours`), cooldown not 0 (the local testing value), `ai_lookup.csv` valid (`ai_lookup_problems()`), where the key comes from, and a note if `db_ai_feedback.sqlite` is in the folder (the app creates it; don't upload one over the server's). Without `ai_config.json` only a note (feature off). Exits non-zero on problems. `--items-only` checks just `db_item.sqlite` and `img_item/`, for a freshly built release folder without user/credentials DBs.

**Old user tables** (2023/24, 372 tables) have no `skipped` column; the old app never stored skips (option 6, the skip option, was never chosen in 33,787 answers). `db_get_userdata()` adds `skipped = 0` for them. Without it, the dashboard's skip filter matched nothing and old students saw no answers at all.

> **Item DB format:** the pool that goes live is built with `tigertools::build_release()` (via `make` in `item_database/`) in the current format (`answer_mode`, the `lower_`/`upper_answeroption_0X` range columns, text `answer_correct`, no stored skip option). An old-format pool doesn't crash the app but breaks it quietly: without `answer_mode` no item can be answered (the answer area renders blank, "Antwort prüfen" never enables), without the range columns numeric options fall back to exact match, and an old skip option shows up as an ordinary (wrong) answer. `dev/check_deploy_dbs.R` checks all three. `db_user.sqlite` needs nothing: legacy skip rows already have `skipped = TRUE`.

The `CMD` starts the app as:
```
R -q -e "options(shiny.port = 3838, shiny.host = '0.0.0.0'); shinytigeR::run_app()"
```

---

## Adding a new dependency

1. `rv add <package>` — updates `rproject.toml` and `rv.lock`
2. Add the package to `Imports:` in `DESCRIPTION`
3. Add `@importFrom pkg fn` to `R/shinytigeR-package.R` (or use `pkg::fn()` in code)
4. Run `devtools::document()` to update `NAMESPACE`
5. Run `rv run deploy/build.R` — the sysreqs API will automatically detect any new system dependencies

Run `rv add <pkg> --dry-run` (or `rv plan` after editing `rproject.toml`) first and look at what else changes. A package needing a newer version of something already locked can shift many packages; pin an older version with a URL entry instead (`{ name = "pkg", url = "https://cran.r-project.org/src/contrib/Archive/..." }`, as for ellmer/httr2). rv refuses to sync while an R session has the library's compiled packages loaded ("we want to remove is in use"): that lists the loaded packages, not version changes; close the session.

## Adding a new item type or learning area

- **New learning area:** Add the full name to `LEARNING_AREA_LEVELS` and a short label to `LEARNING_AREA_LABELS` in `constants.R`. Order matters — it controls display order everywhere.
- **New item type:** Add to `ITEM_TYPE_LABELS` in `constants.R`. The value must exactly match the `type_item` value stored in `db_item.sqlite`.
- **New Bloom level:** Add handling in `mod_dashboard.R` in the `bloom_lvls` vector and the `lbl` switch statement.

## Adding a new module

1. Create `R/mod_<name>.R` with `mod_<name>_ui(id)` and `mod_<name>_server(id, ...)` following the existing module pattern
2. Add the UI call to `R/ui.R` (new `nav_panel`) or to the `renderUI` in `server.R`
3. Register the server inside the `observeEvent(credentials()$user_auth, {...})` block in `server.R`
4. If the module needs to know when the DB was written, accept `write_trigger` as a parameter
