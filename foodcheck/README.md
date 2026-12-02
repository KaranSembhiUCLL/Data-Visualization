# FoodCheck · technical notes

A Shiny dashboard that helps a dietitian decide, for every unvalidated product (`active = 0`), whether it is a
**copy** of a product in the database, a **new** product that needs nutrition values, or a **wrong** entry.
It is built from [`app_diagram.mmd`](app_diagram.mmd): every output answers one user question (Q1–Q8).

## Run it

1. Install R (≥ 4.2) and the packages (one time):
   ```r
   install.packages(c("shiny", "bslib", "DT", "stringdist", "readxl", "httr2"))
   ```
2. Open this folder in RStudio and click **Run App**, or run `shiny::runApp()` in this folder.

The heavy work (loading the Excel files, comparing every new product with every product in the database,
scoring with the learned model) is saved in `cache/` (not in git). The first start takes about 25 s, later starts about 2 s.
The cache is rebuilt automatically when the data or the code that produces it changes.
After a decision only the rows that changed are updated, so the dashboard reacts at once.
D3 is included in `www/`, so the charts work offline. Only *Find nutrition online* (Q3) needs internet.

Decisions, added products, online proposals and filled fields are saved as small event files in
`tools::R_user_dir("FoodCheck", "data")` (outside the repository). The Excel files are never changed.
Set `FOODCHECK_REVIEW_DIR` to use another folder, for example when testing.

## The questions the dashboard answers

| Q | Question of the dietitian | Where |
|---|---|---|
| Q1 | Which products still need a check? | Review queue with search, filters, category and sorting (`output$pending_table`) |
| Q2 | Is this product a copy of one we already have? | Product review: score in %, plain word, threshold line, *Why this score?*, same or different field by field (`match_context`, `score_why`, `comparison_details`, `nutrient_chart`) |
| Q3 | What are its nutrition values? | *Find nutrition online* on Open Food Facts, shown next to the new product, with *Fill from online* for empty fields (`enrich_table`) |
| Q4 | Which categories have the most to check? | Category chart, click to filter (`category_bar`) |
| Q5 | How far am I, and what should I do next? | Progress + backlog flow (`status_counts`) and *Suggested next step* with bulk actions (`priority_action`) |
| Q6 | How sure is the app, and can I trust it? | D3 histogram with adjustable and preview threshold, *Can we trust it?*, method comparison (`score_hist`, `howsure`, `model_evaluation`) |
| Q7 | Are the values even possible / complete? | Nutrition checks on the dashboard and the *Data quality* page for both files (`quality_table`, `text_quality_table`) |
| Q8 | Which other products look alike? | *Other similar products* dropdown with the top 10 (`candidate_pick`, `match_summary`) |

## Our definition of "similar"

**Text file** (names, brands, barcodes, categories)
- A **shared barcode** means the same product, so the score is 1 (100%). Cells with several barcodes are split, and leading zeros are ignored.
- Clues for every pair:
  - *name*: cosine similarity of character 3-grams (handles typos and word order), against both the Dutch name and the French name (`remarks`);
  - *brand*: Jaro-Winkler similarity;
  - *category*: same category or not.
- Two ways to turn the clues into a score (switch in *Which method finds the copies?*):
  - **Name and brand rules**: `0.8 × name + 0.2 × brand` (or `name` when a brand is missing). Default threshold 0.80.
  - **Learned ranking** (default): a logistic regression on name, brand and category, trained by `train_text_model.R`
    and saved in `models/text_match.rds`. Its score is a probability that rarely goes above 0.6, so it has its own default threshold, **0.35**.
- *Why this score?* shows the score as points per clue (10 × weight × clue), with the points needed to reach the threshold.

**Numeric file** (nutrients per 100 g only, no names)
- Nutrients used: energy, protein, fat, saturated fat, carbohydrates, sugar, fibre and salt. Salt is filled from sodium ÷ 400 where it is missing. Starch is left out because it is missing in 83% of rows.
- Each nutrient is `log1p`-transformed and divided by its spread, so energy (hundreds of kcal) does not drown out salt (around 1 g).
- `score = exp(−distance)`, where distance = root-mean-square difference over the nutrients both products have.
- Fewer than 5 shared nutrients → **Not enough data**, rather than "new". Default threshold **0.95**.
- Equal numbers are no proof: 316 rows share exactly the same values with another row, so the app always says to check the label.

The threshold is always adjustable in *How sure is the app?*. At or above the line a product counts as a **possible copy** (orange).

## Can we trust the model?

Known copies = products in the database that share a barcode. The pairs are split into **5 folds by barcode group**,
so every pair is scored by a model that never saw that product (no leakage). Different barcodes are used as non-copies
(54 known copies, 432 non-copies, 486 training pairs).

| Method | Threshold | Known copies found | False alarms |
|---|---|---|---|
| Name and brand rules | 0.80 | 19 of 54 | 0.2% |
| **Learned ranking** | **0.35** | **35 of 54** (95% CI 51–77%) | 2.5% |

Both methods are tested on the same known copies, so we use a paired test (exact McNemar): 16 copies are found only
by the model and 0 only by the rules, p < 0.001. The numbers update live with the threshold under *Can we trust it?*.
Learned weights: intercept −7.74, name 2.92, brand 5.53, same category 0.17.
To rebuild the model: `Rscript train_text_model.R` (from this folder).

## Files

| File | What it does |
|---|---|
| `app.R` | Server logic and the disk cache, wired as in the diagram |
| `R/dashboard.R` | Page layout: dashboard areas, review panel, queue flow and progress |
| `R/comparison.R` | Same-or-different table, similarity meter, *Why this score?*, nutrient profile chart |
| `R/clean.R` | Loading and cleaning (fixes broken accents, splits barcodes, fills salt from sodium) |
| `R/similarity.R` | Definition of "similar" for each dataset |
| `R/model.R` | Learned scores and the trust statistics (CI, McNemar) |
| `R/quality.R` | Checks for missing and impossible values (numeric) and product details (text) |
| `R/enrich.R` | Open Food Facts lookup (Q3) |
| `R/reviews.R` | Event store: decisions, added products, online proposals, filled fields |
| `train_text_model.R` | Trains and cross-validates the text model |
| `models/text_match.rds` | The trained model with its cross-validated scores |
| `www/charts.js` | D3 charts (category bars, histogram) |
| `www/dashboard.js` | Clicks, review panel and filter toggle → Shiny inputs |
| `data/` | The two original Excel files. They are never merged. |

## Findings that shaped the design
- 122 of 152 new text products (and 122 of 154 numeric ones) have **no category**. Q4 shows this as a separate line rather than one huge bar.
- 11 new text products share a barcode with a product in the database: near-certain copies, linked in one click.
- Names alone miss many copies, which is why the barcode rule and the learned model matter.
- About 3,100 text rows had broken accents (`NestlÃ©` instead of `Nestlé`). They are repaired when the data is loaded.
- Impossible values in the numeric file, for example 320 g of protein or 1,380 kcal per 100 g, are flagged and can be rejected together.

## Limitations
- A product validated as new becomes a comparison product for the others only after the scores are recomputed (automatic, but a full recompute of that dataset).
- Online values come from Open Food Facts (filled in by volunteers): the dietitian always checks them against the label. The numeric file has no name or barcode, so it cannot be looked up online.
- There is no undo for saved decisions or bulk actions.
