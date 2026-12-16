# Collaboratory Report

Web report on the Collaboratory community platform (WHO Hub for Pandemic and Epidemic Intelligence): membership, activity, representation, communities and survey results. Built with R and Quarto, published as a static site: https://cpc-analytics.github.io/clb-report/

## Quick start

Needs R, RStudio (it includes Quarto) and Git. Run the commands in RStudio's Terminal tab, from the repository folder.

Once per computer:

```bash
Rscript scripts/install-packages.R
git config core.hooksPath scripts/git-hooks    # refuses commits of data and local files
```

Then copy the local `data/` folder (and `reports/output/me-data-template.xlsx`) into the repository folder; they are never in git.

Each report cycle:

1. In the forum's Data Explorer, run `kpi-history`, `forum-daily` and `communities` and download each result into `data/forum-stats/`.
2. Then:

```bash
Rscript scripts/github-stats.R     # GitHub counts
Rscript scripts/ingest-data.R      # renames the downloads, builds the clean files
quarto preview                     # check every page, then Ctrl+C
quarto publish gh-pages            # renders and publishes the site
```

Details for every input are in [guides/workflow.md](guides/workflow.md).

## Folders

```
index.qmd, pages/    the site
R/                   code the pages use: settings, calculations, loaders, styling
scripts/             commands run by hand
assets/              logo and stylesheet
guides/              workflow and design language
tests/               checks on made-up data
data/                local, not tracked
docs/                build output, not tracked
```

## More

- [guides/workflow.md](guides/workflow.md): inputs, each cycle, definitions, checks
- [guides/design.md](guides/design.md): colors, font, sizes, table and chart rules (WHO Data Design Language)
