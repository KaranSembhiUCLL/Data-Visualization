# FoodCheck · Team F8 — Validation of food products

One dashboard that helps a **dietitian** check every new product (`active = 0`), one by one:
is it a **copy** of a food we already have, a **new** food, or is something **wrong**?
The app gives a tip, the dietitian decides. Decisions are saved, so work is never lost.

The design is inspired by food-diary apps (a progress ring, big coloured tiles, one food at a time),
and all text is in plain language: no jargon, no table codes.

## Run it

0. Put the two data files from the course assignment (Toledo) in `data/`, named `text_food.xlsx` and `numeric_food.xlsx`. They are not in this repository (see `.gitignore`).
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

- `Rscript tests/test_app.R` – 80 checks of the server logic without a browser: data and model, every filter,
  the detail of every one of the 306 foods, deciding/undo/download, adding a food, the online values,
  the guessed shelves, the barcode checks and the numeric trade-off.
  Your `decisions.csv` and `added_foods.csv` are put back afterwards.
- `tests/ui_test.mjs` – 28 clicks in a real (headless) Chrome, also catches JavaScript errors. How to run it is at the top of the file.

## The questions the dashboard answers

Every output answers one question of the dietitian (see `app_diagram.mmd`):

| Q | Question | Where |
|---|---|---|
| Q1 | Which foods still need a check? | list + chips (`output$food_list`, `output$chips`) |
| Q2 | Is this food a copy of one we already have? Are there many? | coloured tip box, "Why does the app think this?", "N foods are above the line" (`output$detail`); for all foods at once: "Are there many look-alikes?" (`output$howsure`) |
| Q3 | What are its nutrition values? | found online in the background, with a link to the source (`output$detail`, 🌐 in the list) |
| Q4 | Which shelves (categories) have the most to check? | clickable shelf bars; foods without a shelf get a guessed one, striped (`output$shelves`, "App's guess" in `output$detail`) |
| Q5 | How far am I? | progress ring + tiles (`output$summary`) |
| Q6 | How sure is the app, and can I trust it? | D3 histogram + statistics, for both files (`output$score_hist`, `output$howsure`) |
| Q7 | Are the numbers even possible? Is the barcode real? | "Numbers look wrong" tip; "Check the details" for barcodes and test entries, ⚠️ in the list (`output$detail`) |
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
| `R/shelf_guess.R` | Guesses a shelf for new foods without one (k-nearest neighbours), and tests how well that works |
| `R/tradeoff.R` | Test copies for the numeric file: copies found and false alarms per "How strict?" |
| `R/barcode.R` | Is the barcode real? Check digit (EAN/UPC), letters, length, GS1 codes, test entries |
| `fetch_online.R` | Background job: looks up all new foods online |
| `www/charts.js` | The D3 histogram (Q6), clickable |
| `www/app.js` | Clicks on the list and buttons → Shiny inputs |
| `cache/` | Saved model and scores (rebuilt when data or code changes). Generated, not in the repo |
| `decisions.csv` | The dietitian's decisions. Generated, not in the repo |
| `added_foods.csv` | Foods typed in with "Add a food". Generated, not in the repo |
| `online_values.rds` | Nutrition values found online (per food, with source and date). Generated, not in the repo |
| `data/` | The two original Excel files (`text_food.xlsx`, `numeric_food.xlsx`). Not in the repo: get them from the course assignment. They are never merged. |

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
| Easy (0.20) | 87 / 117 (65–82%) | 43 / 117 | 45 / 1 | < 0.001 | 12.9% vs 5.8% |
| **Normal (0.35)** | **65 / 117 (46–65%)** | 43 / 117 | 24 / 2 | **< 0.001** | **5.0% vs 5.8%** |
| Strict (0.50) | 41 / 117 (26–44%) | 43 / 117 | 2 / 4 | 0.69 | 1.5% vs 5.8% |

At the default setting the model finds **22 more known copies with fewer false alarms**, and this is very unlikely to be luck.
On Strict it is *not* better at finding copies (p = 0.69); the app says so honestly.
We only test one pre-chosen comparison per setting, so we avoid multiple testing on many thresholds.

**Numeric file: both sides of "How strict?"** (`R/tradeoff.R`, shown live under the histogram)
This file has no names or barcodes, so there are no known copies. We make **300 test copies**: approved foods typed in
again, with every number up to ±5% off and then rounded the way an EU label rounds it (whole kcal; ≥ 10 g to 1 g, smaller
values to 0.1 g; salt to 0.01 g). A copy is *found* when it scores at or above the line against its original.
A **false alarm** is one of 300 other approved foods whose best look-alike among the other approved foods is at or above the line.

| How strict? | Test copies found (95% CI) | False alarms |
|---|---|---|
| Easy (0.90) | 265 / 300 (84–92%) | 69% |
| **Normal (0.95)** | **246 / 300 (77–86%)** | **29%** |
| Strict (0.98) | 88 / 300 (24–35%) | 16% |

The false alarms are an upper bound: 316 rows share exactly the same numbers with another row, and some of them are
real copies. But it also shows the limit of this file: many different foods have almost the same numbers, so the app
can only give a hint and always says "check the package". Normal keeps 82% of the copies with far fewer false alarms than Easy.

## Guessing the shelf (`R/shelf_guess.R`)

122 of 152 new text foods and 122 of 154 numeric foods have **no shelf** (category). The app guesses one, separately for each file,
with a **k-nearest-neighbour classifier** (k = 5):
- *text file*: the 5 approved foods with the most alike **name** (the same 3-gram similarity as the copy model, Dutch and French name);
- *numeric file*: the 5 approved foods with the most alike **numbers** (the same score as for copies).

The 5 look-alikes vote for their shelf, and a closer look-alike counts more. The app only shows a guess when at least 60% of the vote agrees,
and always as a guess ("App's guess", striped in the shelf bars). The dietitian decides; the guess is also in "Download my work".
The guess is **not** used by the copy model: it comes from the name, so the name would count twice.

**Tested** on 400 approved foods (their shelf is known). A food's own copies may not vote (same barcode, or exactly the same numbers),
otherwise the test would be too easy.

| File | Gets a guess | Right when it guesses | Always guessing the biggest shelf |
|---|---|---|---|
| Text (from the name) | 316 / 400 (79%) | **283 / 316 (90%)** | 29% |
| Numeric (from the numbers) | 349 / 400 (87%) | **306 / 349 (88%)** | 27% |

Result in the app: 87 of the 122 text foods and 82 of the 122 numeric foods without a shelf get a guess, so the shelf chart (Q4)
is no longer mostly "no shelf".

## Is the barcode real? (`R/barcode.R`)

Every EAN/UPC barcode ends with a **check digit** (weights 3, 1, 3, 1, … from the right; the sum must end on 0).
A wrong check digit means the barcode was scanned or typed wrong. The app also flags letters or signs in a barcode,
an unusual length (real barcodes have 8, 12, 13 or 14 digits), GS1 codes with extra data (it shows the real barcode inside),
and names that look like a test entry (then the app's tip is "Wrong"). In the new text foods it finds 5:
a wrong check digit (`44227437`), two codes with letters (`9115-NV15`, `X001PNEIJX`), a GS1 code with a date and batch, and a test entry.

## Completing missing values in the numeric file (assignment 3.2)

These foods have no name or barcode, so they can't be looked up online. 68 of the 154 new foods miss at least one
nutrient a label must have. We investigated calculating a missing **energy** value from protein, fat and carbs
(4 / 9 / 4 kcal per gram, 2 for fibre; the same formula that flags "Numbers look wrong"). The formula is accurate:
median error 1 kcal on 9,650 approved foods, within 10% (or 15 kcal) for 96% of them. But all 11 new foods without
energy also miss protein, fat or carbs, so it would not complete a single food. Taking the values of a look-alike would
invent numbers for a food that is *not* a copy. So the app does not fill them in: for a copy, "Same food" takes the values of
its match; for a new food, the dietitian types them from the package.

## Findings that shaped the design
- 122 of 152 new text products (and 122 of 154 numeric ones) have **no category**. Q4 shows this as a separate line rather than as one huge bar,
  and the app guesses a shelf for most of them (about 9 out of 10 guesses are right).
- 11 new text products share a barcode with an approved product, so they are near-certain copies.
- Names alone miss many copies: with the old fixed rule only 37% of the known copies were found.
- About 3,100 text rows had broken accents (`NestlÃ©` instead of `Nestlé`). They are repaired when the data is loaded.
- Impossible values in the numeric file, for example 320 g of protein or 1,380 kcal per 100 g, are flagged as "Numbers look wrong".

## Limitations
- A food that the dietitian approves as "New food" is not yet used as a comparison for the other new foods. In the real app it would become `active = 1`, and the scores would be computed again.
- Online values are a proposal: Open Food Facts is filled in by volunteers, so the dietitian always checks them (the link to the source is shown).
- The numeric file has no name or barcode, so its foods cannot be looked up online.
- The guessed shelf is a proposal and is not saved as the food's shelf; it is only in the download. It is also not used by the copy model.
- The numeric trade-off uses test copies that we made ourselves (±5%, label rounding). Real re-entered foods may differ in other ways.

## Design choices (from the feedback and the lessons)
- **One dashboard, no tabs, no Q-codes on screen.** It is made for a dietitian, not a developer. The Q-numbers live in the diagram and in this README.
- **One food at a time**, with three big buttons (Same food / New food / Wrong) and the app's tip marked with a star. After a decision the next food opens.
- **Colours with meaning**: orange = could be a copy, green = looks new, red = numbers wrong, grey = not enough info. Every colour also has an icon and a word, so it works for colour-blind users.
- **No pie or donut charts for comparisons.** Shelves are sorted bars. The progress ring shows one number (how far am I), like a calorie ring, not a comparison of parts.
- **Annotations on the chart**: the dashed line says where "copy" starts, and the little lines show the known copies.
- **Honest uncertainty**: the histogram shows that most scores are low, the statistics show the confidence interval, and the numeric file always warns that equal numbers are no proof.
