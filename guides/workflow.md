# Workflow

Detail behind the README: inputs, each cycle, definitions and checks.

## Data folder

| Folder | Content |
|---|---|
| `raw/` | every new file, as downloaded: forum queries, country files (`output_with_country….csv`), `pulse-survey-YYYY-MM.csv`, `survey-<YY>H<N>.xlsx`. The ingest script sorts them |
| `clean/` | written by the ingest script. `geo-country.csv` has one row per country with its number of members |
| `reference/` | `community-tags.csv`, `country-codes.xlsx`, `domain-institutions.csv`, and the M&E data template (`me-data-template.xlsx`) |
| `forum-stats/` | filled by the scripts: forum query downloads (`forum-daily-`, `communities-`, `kpi-history-YYYY-MM-DD.csv`) and GitHub counts (`github-YYYY-MM-DD.csv`). Counts only; only the newest file of each is kept |

Surveys kept in `raw/survey/` are still found. The raw folder can also live outside the repository: set `CLB_RAW_DIR` to it.

## Each report cycle

1. Run the three forum queries in Data Explorer and download the results into `data/raw/` (see Forum queries below).
2. Count the GitHub repositories: `Rscript scripts/github-stats.R` (see GitHub below).
3. Update the other inputs when they change: country file and surveys (into `data/raw/`), the M&E data template.
4. Build the clean files:

   ```bash
   Rscript scripts/ingest-data.R
   ```

   Options: `--force` rebuilds every clean file, `--delete-raw` removes raw files once ingested. The script also moves fresh forum query downloads to `data/forum-stats/` and **deletes older forum query files**, keeping the newest of each type. It prints file names and row counts only.
5. Preview the site locally and check every page, then stop the preview (Ctrl+C):

   ```bash
   quarto preview
   ```

   Draft pages stay empty and unlinked on the published site, whatever the preview shows. To check the M&E page in full, use `quarto preview pages/me.qmd --profile dev` (preview only, never publish with that profile).
6. Publish to the `gh-pages` branch (this renders the site first, so no separate `quarto render` is needed):

   ```bash
   quarto publish gh-pages
   ```

The date under the title of the main page is the latest date in the `kpi-history` download.

## GitHub

`scripts/github-stats.R` counts the public repositories of the WHO-Collaboratory organisation from GitHub's API and writes `data/forum-stats/github-YYYY-MM-DD.csv` (columns `date`, `measure`, `value`; counts only, no names). Repositories that are no community resource are left out (`github_exclude` in `R/shared/config.R`). Used on the Engagement page (repositories section) and in the M&E Engagement and reach panel.

It runs without a token, within GitHub's 60 requests an hour; stars are then today's total only, because GitHub says when each star was given only to signed-in requests. With a token, stars get their quarterly history too: create a personal token with no permissions (GitHub, Settings, Developer settings, Personal access tokens) and put `GITHUB_TOKEN=<token>` in `~/.Renviron`. If GitHub's hourly limit is reached, the script says when to try again.

| Measure | Definition |
|---|---|
| Repositories, stars, forks | Counted at each quarter-end and today; ones removed since are not counted. Without a token, stars today only |
| Contributors | People with at least one commit on a main branch in the quarter (today: the last 90 days) |
| Active repositories, commits | Repositories with a commit, and commits, in the quarter (today: the last 90 days) |

Views and clones are not included: GitHub keeps them for 14 days and shows them only to organisation admins. Keeping them would need an admin to set up a weekly job (for example a GitHub Action with an admin token) that stores them.

## Manual inputs

The data template (`data/reference/me-data-template.xlsx`, local only) is the list of every input of the report: its Read me says who provides each one, when, how to record it and what it feeds, and the other sheets are filled by hand. The report reads "Tool figures by quarter" (one row per tool, quarter and measure; rows without a value are skipped), "WordPress details by quarter" and "Events and webinars" (Engagement and reach, and the proposed activities led by communities of practice; events organised by "Collaboratory" are Secretariat events); the other sheets are not shown yet. Every new manual input gets a row in the Read me and, if it is filled by hand, its own sheet.

WordPress: Koko Analytics in WordPress admin, tracking since 22 January 2026 (Q1 2026 is partial). Each quarter, set Custom start and end dates to the quarter and fill:

| Template rows | From Koko Analytics |
|---|---|
| Visitors, Pageviews | Total visitors, Total pageviews |
| Visitors from sign-in page | Referrers: the `whocollaboratory.b2clogin.com` row (members arriving after signing in) |
| Visitors from other websites | Referrers: all rows added up except `whocollaboratory.b2clogin.com` and `collaboratory.who.int` |
| Posts published | WordPress Posts list, published in the quarter |
| Sheet "WordPress details by quarter" | Pages: the first 10 rows, with a page type |

The report works out pageviews per visitor and shows all of these, with the latest quarter's top pages, in the M&E Engagement and reach panel.

## Forum queries

Three Data Explorer queries, SQL in `queries/`. Save each in Data Explorer under the name of its file (without `.sql`), run it, and download the result into `data/raw/`; the ingest script moves it to `data/forum-stats/<name>-YYYY-MM-DD.csv`. They return counts only, no member data.

| Query | Columns | Used for |
|---|---|---|
| `forum-daily` | `day`, `measure`, `count` | monthly signups, topics, posts and likes (Growth and Engagement pages); files and links shared per quarter (M&E) |
| `communities` | `Category_Id`, `Category`, `Parent_Category_Id`, `Topics`, `Posts`, `Likes` | activity of the largest CoPs (Communities page) |
| `kpi-history` | `date`, `population`, `measure`, `key`, `value` | members, new members, active members, posting, engagement levels, retention and the monthly tables (Overview, Growth, Engagement); institutions and WHO share (Overview, Representation); community memberships (Overview, Communities); members, e-mail domains and memberships per quarter (M&E) |

Topics, posts and likes of a CoP are those of its forum category and every subcategory below it. The category of each CoP is set in `cfg$cop_categories` in `R/shared/config.R`; a CoP missing there, or a new category after a forum restructure, shows n/a until it is added.

`kpi-history` has the report's settings written into it (windows, thresholds, the Secretariat group), each labelled like `90 /* active_days */`; `tests/test-metrics.R` checks they match `R/shared/config.R`, so change both together. Past dates are rebuilt from the forum's dated tables (daily visits with reading time, posts, likes, topic views, group memberships). Accounts and group memberships removed since are not in the forum any more, so past counts can be slightly lower than they were at the time. Community memberships come as the number of members per combination of groups, never who is in which group; the report applies the community roll-up of `community-tags.csv` to them.

## Code

- `R/shared/`: settings in `config.R`; calculations shared by the report and the M&E page in `metrics.R`; data reading, quarters, chart and table styles.
- `R/report/`: one file per report topic (`weekly-kpis.R`, `monthly-activity.R`, `regions.R`, `communities.R`, `survey.R`).
- `R/me/`: M&E-only code (loaded together by `R/me/load.R`), plus `assets/me.css`.
- File names use hyphens (`me-calc.R`); function names use underscores, with `me_` for M&E functions and `plot_` for charts.

## Definitions

All values are set in `R/shared/config.R`; the calculations are in `R/shared/metrics.R`.

| Measure | Definition |
|---|---|
| Member | Account that is not a system account or a placeholder-e-mail account (`kpi-history`) |
| Active | Visited within 90 days of the date (0 to 89 days before it). Dormant: last visit 90 to 179 days before. Uninterested: 180 days or more |
| Posting activity | Posted in a forum topic within 30 days of the date (private messages not counted) |
| Engagement level | Reading minutes per month, averaged over the 90 days before the date: high 15 or more, moderate 2 or more, otherwise barely |
| Long-term retention | Of the accounts at least 12 months old, the share with no gap above 90 days between visits across the previous 12 months |
| New members | Accounts created in the 30 days up to the latest date of `kpi-history` |
| Monthly tables (Engagement) | Averages per member over the 30 days before the latest date and before the date 30 days earlier |
| Cross-community connection | Members in two or more top-level communities of practice. A member of a subgroup, or of a CoP nested in another CoP, belongs to the parent CoP (same roll-up as the sizes table) |
| Institutions | Distinct e-mail domains, personal mail providers (`personal_email_domains` in `R/shared/config.R`) left out. The Overview rounds down to a multiple of 50 |
| WHO-affiliated | E-mail domain `who.int` or a subdomain of it |
| Geographic reach | Distinct countries in the country file that map to a WHO region |
| KPI targets | Set in `R/shared/config.R` |

## M&E section (in progress)

`pages/me.qmd`, code in `R/me-*.R` (loaded by `R/me/load.R`) and `R/shared/quarters.R`, settings in `R/shared/config.R` (`me_*`). Each metric's definition as agreed with the team (baseline, target, mechanism, frequency, responsible) is in `me_specs` in `R/me/me-specs.R`; edit it there when a definition changes.

**Not published yet.** The page is listed under `drafts` in `_quarto.yml`, so `quarto render` and `quarto publish` leave it empty and unlinked. To see it in full, preview it with the local profile in `_quarto-dev.yml`: `quarto preview pages/me.qmd --profile dev`. Never publish with that profile. To publish the page, remove it from `drafts`.

**Quarters.** Members, institutions and members in 2+ communities of each quarter since 2024 come from `kpi-history` at quarter-end, so no download is needed at quarter-end itself.

| Measure | Definition |
|---|---|
| Members | Accounts at quarter-end (`kpi-history`), with the Overview's member definition |
| Growth (CQGR) | (end members ÷ start members)^(1 ÷ quarters) − 1, per quarter and over the latest 4 quarters; the 4-quarter rate projects membership 4 quarters ahead |
| Institutions | As on the Overview, but exact, from the e-mail domains at quarter-end (`kpi-history`). Top institutions group domains by institution: `who.int` and subdomains, then `data/reference/domain-institutions.csv`; personal mail (`personal_email_domains`) is left out |
| Regions | Share of members whose country maps to a WHO region, as on the Representation page. Each quarter uses `geo-country_<year>_q<N>.csv` when present, otherwise the current file stands in for the latest quarter |
| Members in 2+ communities | As on the Communities page (`cross_community()`), from the memberships at quarter-end (`kpi-history`); past quarters use today's community tag file |

Baselines and targets are in `R/shared/config.R`; the page checks each baseline against the value of its quarter.

**Manual data and survey.** Hand-collected M&E data is kept in `data/reference/me-data-template.xlsx` (local only). The M&E survey is not in the template: save each edition's export as it is in `data/raw/survey-<YY>H<N>.xlsx` (`26H2` = second half of 2026) and run the ingest script. It reads the `All` tab, keeps only the answer columns (found by the start of each question, `me_survey_questions` in `R/shared/config.R`) and writes `data/clean/survey-<YY>H<N>.csv`; e-mail, name, contact and free-text columns are dropped, and it stops if a kept value looks like an e-mail address. Use `--delete-raw` to remove the export afterwards. Each edition also gets its own tab on the Survey page, newest first, with the same figures as the M&E page. The calculation rules are in Calculation details on the M&E page; the answers that count as less effort or time to insight are `me_insight_answers` in `R/shared/config.R`.

**Domain reference.** `Rscript scripts/domain-worklist.R` adds every e-mail domain of the latest `kpi-history` date to `data/reference/domain-institutions.csv` with a blank institution to fill in (pre-filled for well-known domains from `R/me/domain-seed.R`). Filled rows are never changed; blank rows are ignored.

**Calculation details.** The first item is an indicator tracking table (one row per indicator, one column per quarter); each KPI then has a collapsible item for what does not fit a row (method, inputs, breakdowns).

**PDF.** Readers use the page's Export as PDF button (the browser's print dialog, Save as PDF). The print layout is the `@media print` block in `assets/me.css`.

## Git guard

`scripts/git-hooks/` holds a pre-commit and a pre-push check that refuse files which must stay local (data, docs, spreadsheets, local notes). Turn it on once per clone:

```bash
git config core.hooksPath scripts/git-hooks
```

## Checks

```bash
Rscript tests/test-metrics.R
Rscript tests/test-ingest.R
Rscript tests/test-quarters.R
Rscript tests/test-me.R
```

They run on made-up data and read no files from `data/`. `test-me.R` also checks that the report and the M&E page give the same members, institutions, 2+ communities share and regional shares.

## To discuss with the client

- **Parent membership is not enforced on the platform.** Discourse groups are independent, so a member of a subgroup or nested CoP is often not in the parent group (for example Epiverse: 22 in the main group, 94 including Trainees and Fellows). The report counts everyone in a parent's groups and CoPs in the parent's total, except CoPs that belong to a Network (only IPSN has them), which are counted on their own. Ask whether the platform should add subgroup members to their parent group automatically, so group sizes on the forum match the report.
