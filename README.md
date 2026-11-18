# LLM-assisted RWE analysis in R

Workshop example for the Deming conference. It uses Positron, Quarto, Shiny and querychat on a fully synthetic claims database to answer a feasibility question: is there enough real-world data, in the right subgroups, to support the study we want to design?

All data is simulated. See [data/README.md](data/README.md) for the schema and what is built into it.

**New to real-world evidence?** Read [docs/rwe-primer.md](docs/rwe-primer.md) first. It explains claims, ICD-10 codes, index dates, cohort building and every control in the app.

## Setup

1. **Packages:** `shiny`, `bslib`, `bsicons`, `dplyr`, `tidyr`, `lubridate`, `ggplot2`, `reactable`, `DBI`, `duckdb`, `dbplyr` (for the R refresher), `ellmer`, `querychat`, `shinychat`, `brand.yml`, `yaml`.
2. **Build the data** (about 1.5 minutes, 58 MB, git-ignored):
   ```sh
   Rscript data-raw/simulate_endo_data.R
   ```
3. **Chat key (optional):** add `AZURE_AI_API_KEY=...` to `~/.Renviron`. Never commit it or paste it anywhere. If the project folder has its own `.Renviron`, R reads that one instead. Restart R after editing. To check it loaded: `nzchar(Sys.getenv("AZURE_AI_API_KEY"))`.
4. **Model (optional):** set `RWE_LLM_MODEL` to `gpt-6.1-sol` (default), `claude-haiku-5-5`, `grok-4-1-fast-reasoning` or `grok-4.7`.
5. **Run:** `shiny::runApp("app")`. Without a key the app still works, and a yellow banner says the chat is off.

## Layout

| Path | What it is |
|---|---|
| `data-raw/simulate_endo_data.R` | Generator for `data/rwe.duckdb` (seed 20261028) |
| `data-raw/dx_codes.csv` | ICD-10-CM codes and how often each appears |
| `app/app.R` | The Shiny app: Feasibility, Data explorer, About the data |
| `app/R/cohort.R` | Study populations, cohort criteria, attrition, subgroup counts |
| `app/R/plots.R` | Attrition and subgroup charts |
| `app/R/llm.R` | Azure AI Foundry client for the chat |
| `app/R/chat_tools.R` | Chat tool that sets the cohort sidebar |
| `app/querychat/` | What the chat is told: data dictionary, instructions, greeting |

## Demo script

Numbers below come from the default seed. Chat answers vary between runs and models, so read them live rather than promising exact wording. Before you start, rebuild the data, restart R, open the app, and check that the chat panel says hello.

### 1. Motivating example (3 min)

- **Say:** we want to study GnRH antagonist users with endometriosis and compare them across age bands and regions. Before writing a protocol, do we have enough patients in each subgroup?
- **Show:** the **About the data** tab. Point out: 500,000 enrollees from 2018 to 2023, two study populations, and every row is synthetic.

### 2. R refresher (5 min)

In the Positron console:

```r
library(dplyr)
con <- DBI::dbConnect(duckdb::duckdb(), "data/rwe.duckdb", read_only = TRUE)
tbl(con, "diagnoses") |> filter(dx_code %like% "N80%") |> count(dx_code, sort = TRUE)
tbl(con, "diagnoses") |> filter(dx_code %like% "N80%") |> distinct(patient_id) |> count()
DBI::dbDisconnect(con)
```

- **Say:** `tbl()` is lazy, so the SQL runs in DuckDB and only the result comes back to R.
- **Expect:** 19,311 patients with any N80 claim.

### 3. Writing R with an LLM (10 min)

In Positron Assistant, ask:

> Using dplyr on the DuckDB tables in data/rwe.duckdb (see data/README.md), count women with an endometriosis claim, aged 18-50 at their first claim, with 2+ N80 claims and 12 months of enrollment before and after the first claim. Show the count after each step.

- **Compare** the answer with the funnel in `data/README.md` (19,311 → 19,231 → 18,347 → 12,044 → 3,443).
- **Teaching points:**
  - Enrollment can have gaps, so "12 months before and after" has to use the spell that contains the index date.
  - Age is measured at the index date, not today.
  - A few men carry miscoded N80 claims.
  - Check the LLM's code against a known answer before trusting it.

### 4. Quarto report and HTML dashboard (to be built)

Planned: the same funnel and subgroup grid as a parameterised Quarto report, reusing `app/R/cohort.R` and `app/R/plots.R`.

### 5. Shiny app (10 min)

Open the **Feasibility** tab with the defaults (Endometriosis, women 18–50, 2+ claims, 12 months before and after, pharmacy coverage, GnRH antagonist).

1. **Read the defaults.** The cohort has **261** patients. The attrition chart shows the big drop at the enrollment steps. In the age × region grid only **1 of 16** cells reaches 30 (South 35–44, 46 patients).
2. **Relax the case definition.** Set *Minimum endometriosis claims* to 1. The cohort rises to **407**, and **6 of 16** cells reach 30. Say: this buys sample size at the cost of more false positives.
3. **Relax enrollment instead.** Set claims back to 2, then set both enrollment fields to 6 months. The cohort rises to **477**, and **8 of 16** cells reach 30.
4. **Drop the treatment requirement.** Set *Treatment after index* to "Not required" and set enrollment back to 12 months. The cohort is **3,115**, and every cell reaches 30. Say: the treatment is the real bottleneck, not the disease.
5. **Diagnosis criteria.** Set treatment back to GnRH antagonist. Under *Diagnosis criteria*, include `G43*` (migraine) and `K58.9` (IBS) with "Any of these" in the baseline window. The cohort drops to **35**.
6. **Data explorer tab.** Turn on *Only patients in the current cohort*, then pick `prescriptions`. Say: you can check row-level data behind any number.

### 6. Querychat chat (15 min)

Reset the app (reload the browser page) so the sidebar is back to defaults. Then work through the prompts in order.

1. **Click the first suggestion in the chat greeting:**
   > Women aged 15 to 50 who were pregnant or gave birth and used a contraceptive in the year before the pregnancy
   - **Expect:**
     - The sidebar switches itself to **Pregnancy**, age 15–50, exposure **Any contraceptive**.
     - The grid shows age band × contraceptive method.
     - The cohort is **3,969**, and 14 of 20 cells reach 30.
     - The chat lists the settings it changed and says the 12-month window is a choice.
   - **Say:**
     - The chat drives the same controls you can see and change, not a hidden filter.
     - Age is measured at the estimated pregnancy start, not at delivery. Ask the audience whether that is what they meant.
2. **Ask:**
   > Only pregnancies that started while she was still on her method
   - **Expect:** the exposure changes to *Conceived on a contraceptive*. The cohort drops to **694**, and only **5 of 20** cells reach 30. The vaginal ring and progestin-only pill cells are thin.
3. **Ask:**
   > Can we estimate the failure rate of the vaginal ring from this?
   - **Expect:** the chat explains that a cohort of pregnant women has no denominator. Efficacy needs all users of the method and their time on it.
   - **Say:** the LLM helps frame the study design, not just the SQL.
4. **Ask:**
   > Relax it: 1 pregnancy claim is enough and don't require enrollment after the pregnancy start
   - **Expect:** the cohort rises to **936**, and 7 of 20 cells reach 30. The *Enrolled after index* control moves to 0.
5. **Ask a question the sidebar can't express:**
   > Keep only women on PPO plans
   - **Expect:** a blue "Chat filter" note appears above the value boxes, collapsed. Click it to show the SQL. A *Chat filter* step appears in the attrition chart.
6. **Switch back to endometriosis:**
   > Back to endometriosis: which ICD-10 codes are most common in the 12 months before index?
   - **Expect:** the population switches, and the chat answers with a table and its SQL. Point out that it looked up the codes in `dx_codes` rather than guessing.
7. **Optional trap:** ask "How many women had a pregnancy test?"
   - **What to watch:** a good answer separates positive (Z32.01) from negative (Z32.02) tests. A careless one counts both.
   - **Say:** this is why the chat must show its codes and SQL.

Optional: restart with `RWE_LLM_MODEL=grok-4.7` and repeat prompt 1. Models differ in whether they respect the active filters and how much they explain. That variation is a good discussion point.


## Troubleshooting

- **No chat panel:** the key isn't loaded. Restart R and check `nzchar(Sys.getenv("AZURE_AI_API_KEY"))`.
- **"read_only can't be applied to the database instance":** an earlier connection in the same R session still holds the file. The generator and the app now release it themselves. If you opened your own connection, run `DBI::dbDisconnect(con)` and `duckdb::duckdb_shutdown(drv)`, or restart R.
- **Numbers differ from this script:** rebuild the data with the generator. It always produces the same database.

# Authorship

This example was built be **Esteban Jenkins**, Associate Director of Data Science and AI/ML, Organon.