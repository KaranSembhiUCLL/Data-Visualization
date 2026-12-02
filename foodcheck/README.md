# FoodCheck · Team F8 — Validation of food products

One dashboard that helps a **dietitian** check every new product (`active = 0`), one by one:
is it a **copy** of a food we already have, a **new** food, or is something **wrong**?
The app gives a tip, the dietitian decides. Decisions are saved, so work is never lost.

The design is inspired by food-diary apps (a progress ring, big coloured tiles, one food at a time),
and all text is in plain language: no jargon, no table codes.

## Run it

1. Install R (≥ 4.2) and the packages (one time):
   ```r
   install.packages(c("shiny", "bslib", "stringdist", "readxl", "httr2", "jsonlite"))
   ```
2. Open this folder in RStudio and click **Run App**, or run `shiny::runApp()` in this folder.

The heavy work (training the model, comparing every new food with every approved food) is saved in
`cache/`, so the app starts in about 1 second. If the data or the model code changes, the cache is
rebuilt automatically (about 35 seconds, once). D3 is included in `www/`, so the app works offline.
Only the online values need internet.

At start-up the app also starts `fetch_online.R` in the background (a separate R process). It looks up
the new foods on Open Food Facts, slowly (about 10 per minute, as the site asks), and saves what it finds
in `online_values.rds`. The next time the dietitian opens the app, the values are already there
(🌐 in the list). Without internet it simply stops and tries again next time. Run it by hand with
`Rscript fetch_online.R`, or switch it off with the environment variable `FOODCHECK_NO_FETCH=1`.

## Tests

- `Rscript tests/test_app.R` – 59 checks of the server logic without a browser: data and model, every filter,
  the detail of every one of the 306 foods, deciding/undo/download, adding a food and the online values.
  Your `decisions.csv` and `added_foods.csv` are put back afterwards.
- `tests/ui_test.mjs` – 28 clicks in a real (headless) Chrome, also catches JavaScript errors. How to run it is at the top of the file.

## The questions the dashboard answers

Every output answers one question of the dietitian (see `app_diagram.mmd`):

| Q | Question | Where |
|---|---|---|
| Q1 | Which foods still need a check? | list + chips (`output$food_list`, `output$chips`) |
| Q2 | Is this food a copy of one we already have? Are there many? | coloured tip box, "Why does the app think this?", "N foods are above the line" (`output$detail`) |
| Q3 | What are its nutrition values? | found online in the background, with a link to the source (`output$detail`, 🌐 in the list) |
| Q4 | Which shelves (categories) have the most to check? | clickable shelf bars (`output$shelves`) |
| Q5 | How far am I? | progress ring + tiles (`output$summary`) |
| Q6 | How sure is the app, and can I trust it? | D3 histogram + statistics (`output$score_hist`, `output$howsure`) |
| Q7 | Are the numbers even possible? | "Numbers look wrong" tip (`output$detail`) |
| Q8 | Which other foods look alike? | look-alikes under the comparison (`output$detail`) |
| Q9 | What did I decide? | "Download my work" (`output$download`) |

**How does it work when a new food is added?** Press **Add a food** (in the real app: scan a barcode).
The new food is checked at once against all approved foods with the same model and rules, it gets a tip,
it joins the list (saved in `added_foods.csv`), and for foods with a name the app looks up its values online right away.

**Interaction** (lesson checklist)
- The D3 histogram is also an **input**: tap a bar → the list only shows those foods (`input$score_hist_click`).
- Tiles, chips and shelf bars are filters too. All filters share one selection (`visible()`), so list, detail and chart stay in sync.
- The online lookup only runs when you press the button (`observeEvent(input$lookup)`).
- The search box is debounced (250 ms).

## Files

| File | What it does |
|---|---|
| `app.R` | UI and server, wired as in `app_diagram.mmd` |
| `R/clean.R` | Loading and cleaning (fixes broken accents, splits barcodes, fills salt from sodium) |
| `R/model.R` | The logistic regression that learns what makes two foods the same (text file) |
| `R/similarity.R` | Scores of every new food against every approved food |
| `R/quality.R` | Rules for missing and impossible values, in plain sentences (Q7) |
| `R/enrich.R` | Open Food Facts lookup (Q3) |
| `R/helpers.R` | Words, decisions file, cache, points explanation and statistics |
| `R/added.R` | Adding a new food, and saving/reading the online values |
| `fetch_online.R` | Background job: looks up all new foods online |
| `www/charts.js` | The D3 histogram (Q6), clickable |
| `www/app.js` | Clicks on the list and buttons → Shiny inputs |
| `cache/` | Saved model and scores (rebuilt when data or code changes) |
| `decisions.csv` | The dietitian's decisions |
| `added_foods.csv` | Foods typed in with "Add a food" |
| `online_values.rds` | Nutrition values found online (per food, with source and date) |
| `data/` | The two original Excel files. They are never merged. |

## How the app decides "copy"

**Text file** (names, brands, barcodes)
- A **shared barcode** means the same product, so the chance is 100%. Cells with several barcodes are split, and leading zeros are ignored.
- Otherwise a **logistic regression** gives the chance that two foods are the same. It uses three clues:
  - *name*: cosine similarity of character 3-grams (handles word order and typos), against both the Dutch name and the French name (`remarks`);
  - *brand*: Jaro-Winkler similarity, or "brand missing";
  - *shelf*: same category, different category, or unknown.
- **Learned, not guessed.** Before, we picked the weights ourselves (`0.8 × name + 0.2 × brand`, threshold 0.80).
  Now the model learns them from the data: the 117 pairs of approved foods that share a barcode are known copies,
  and look-alikes with a *different* barcode (same brand or closest name) plus random pairs are known non-copies (1,050 pairs).
  Learned weights: intercept −8.01, name 4.18, brand 4.58, brand missing 2.80, same shelf 0.38, shelf unknown 0.59.
- **Explainable.** The model is a sum, so the app shows it as points (10 × weight × clue) in
  "Why does the app think this?". With "Normal" a food needs 74 points to be called a copy (67 on Easy, 81 on Strict).
- **How strict?** Easy = 0.20, Normal = 0.35, Strict = 0.50. Normal was chosen to have the same false-alarm rate as the old rule.

**Numeric file** (nutrients per 100 g only, no names)
- Nutrients used: energy, protein, fat, saturated fat, carbohydrates, sugar, fibre and salt. Salt is filled from sodium ÷ 400 where it is missing. Starch is left out because it is missing in 83% of rows.
- Each nutrient is `log1p`-transformed and divided by its spread, so energy (hundreds of kcal) does not drown out salt (around 1 g).
- `score = exp(−RMS difference)` over the nutrients both foods have. Fewer than 5 nutrients → "Not enough info".
- How strict? 0.90 / 0.95 / 0.98. Nutrients alone are no proof: 316 rows share exactly the same values with another row, so the app always says "check the package".

## Can we trust the model? (shown live under the histogram)

All numbers are **cross-validated** (5 folds): every pair is scored by a model that never saw that pair.
Both rules are tested on the **same 117 known copies**, so we use a paired test (exact McNemar).

| How strict? | Copies found (95% CI) | Old rule (0.8) | Found only by new / only by old | McNemar p | False alarms new vs old |
|---|---|---|---|---|---|
| Easy (0.20) | 87 / 117 (66–82%) | 43 / 117 | 45 / 1 | < 0.001 | 12.9% vs 5.8% |
| **Normal (0.35)** | **65 / 117 (46–65%)** | 43 / 117 | 24 / 2 | **< 0.001** | **5.0% vs 5.8%** |
| Strict (0.50) | 41 / 117 (27–44%) | 43 / 117 | 2 / 4 | 0.69 | 1.5% vs 5.8% |

At the default setting the model finds **22 more known copies with fewer false alarms**, and this is very unlikely to be luck.
On Strict it is *not* better at finding copies (p = 0.69); the app says so honestly.
We only test one pre-chosen comparison per setting, so we avoid multiple testing on many thresholds.

## Findings that shaped the design
- 122 of 152 new text products (and 122 of 154 numeric ones) have **no category**. Q4 shows this as a separate line rather than as one huge bar.
- 11 new text products share a barcode with an approved product, so they are near-certain copies.
- Names alone miss many copies: with the old fixed rule only 37% of the known copies were found.
- About 3,100 text rows had broken accents (`NestlÃ©` instead of `Nestlé`). They are repaired when the data is loaded.
- Impossible values in the numeric file, for example 320 g of protein or 1,380 kcal per 100 g, are flagged as "Numbers look wrong".

## Limitations
- A food that the dietitian approves as "New food" is not yet used as a comparison for the other new foods. In the real app it would become `active = 1`, and the scores would be computed again.
- Online values are a proposal: Open Food Facts is filled in by volunteers, so the dietitian always checks them (the link to the source is shown).
- The numeric file has no name or barcode, so its foods cannot be looked up online.

## Design choices (from the feedback and the lessons)
- **One dashboard, no tabs, no Q-codes on screen.** It is made for a dietitian, not a developer. The Q-numbers live in the diagram and in this README.
- **One food at a time**, with three big buttons (Same food / New food / Wrong) and the app's tip marked with a star. After a decision the next food opens.
- **Colours with meaning**: orange = could be a copy, green = looks new, red = numbers wrong, grey = not enough info. Every colour also has an icon and a word, so it works for colour-blind users.
- **No pie or donut charts for comparisons.** Shelves are sorted bars. The progress ring shows one number (how far am I), like a calorie ring, not a comparison of parts.
- **Annotations on the chart**: the dashed line says where "copy" starts, and the little lines show the known copies.
- **Honest uncertainty**: the histogram shows that most scores are low, the statistics show the confidence interval, and the numeric file always warns that equal numbers are no proof.
