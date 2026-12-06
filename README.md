# FoodCheck · Team F8 — Validation of food products

## What is the project about?

A food diary app has a database of products. Products checked by a dietitian are `active = 1`. When a user scans a product that isn't in the database yet, it is added as not validated: `active = 0`.

The problem is that such a "new" product often already exists under a slightly different name. "Creamy Rasberry-Yogurt" is the same product as "Yoghurt Creamy framboos". If the dietitian approves everything blindly, the database fills up with duplicates.

Our app, **FoodCheck**, helps the dietitian choose one of three options for every new product:

- **It is a copy.** Copy the values from the existing product.
- **It is genuinely new.** The app has already looked up its nutritional values online.
- **It is wrong.** For example 320 g of protein per 100 g, or a barcode that can't be real. Remove it.

The app gives a tip; the dietitian decides.

## The two files

We received two Excel files, and we are not allowed to merge them:

- `text_food`: name, brand, barcode, category and a French name (`remarks`). No nutritional values.
- `numeric_food`: only nutritional values such as energy, fat, sugar and salt. No names.

So each file needs its own definition of "similar". That is the core of the assignment.

## Getting the data

The dataset is **not** in this repository. Get the two Excel files from the course assignment on Toledo (Data Visualisation & Analytics, MBI86h) and put them here, with exactly these names:

```
foodcheck/data/text_food.xlsx      # names, brands, barcodes, categories
foodcheck/data/numeric_food.xlsx   # nutrients per 100 g, no names
```

The folder `foodcheck/data/` is in `.gitignore`, together with everything the app generates from the data (`cache/`, `decisions.csv`, `added_foods.csv`, `online_values.rds`), so none of it is uploaded.

## Run it

0. Put the two data files in `foodcheck/data/` (see above).
1. Install R (≥ 4.2) and the packages (one time):
   ```r
   install.packages(c("shiny", "bslib", "stringdist", "readxl", "httr2", "jsonlite"))
   ```
2. Open the `foodcheck/` folder in RStudio and click **Run App**, or run `shiny::runApp("foodcheck")` from this folder.

The first start takes about 35 seconds (the app trains its model and compares every new product with every approved one). After that it is saved in `foodcheck/cache/` and the app starts in a few seconds.
All technical details, the statistics and the file list are in [`foodcheck/README.md`](foodcheck/README.md). The blueprint of the app is the Mermaid diagram [`foodcheck/app_diagram.mmd`](foodcheck/app_diagram.mmd).

## How we did it

### 1. Cleaning the data

- **Broken accents:** about 3,100 rows showed "NestlÃ©" instead of "Nestlé". We repaired them.
- **Barcodes:** some cells held several barcodes separated by `;`. We split them.
- **Salt and sodium:** they carry the same information (salt = sodium ÷ 400), so we use only one of them.

### 2. "Similar" in the text file

- **Same barcode:** then it is certainly the same product, and the chance is 100%.
- **Otherwise a trained model** (logistic regression) gives the chance that two products are the same. It uses three clues:
  - *name*: we cut each name into pieces of 3 letters ("yog", "ogh", "ghu"…) and count how many pieces two names share. This also works with typos and when words are in a different order. We also compare with the French name, because scanned products are often in French while the database is in Dutch;
  - *brand*: how alike the brands are, or "brand missing";
  - *shelf*: same category, different category, or unknown.
- **Learned, not guessed.** In our first version we chose the weights ourselves (0.8 × name + 0.2 × brand). Now the model learns them: the 117 pairs of approved products that share a barcode are known copies, and 1,050 pairs of different products are known non-copies.
- **Explainable.** The model is a sum, so the app shows it as points per clue in "Why does the app think this?".

### 3. "Similar" in the numeric file

- **Distance between profiles:** we measure how far apart the nutritional values of two products are.
- **Scale first:** otherwise energy (hundreds of kcal) counts far more than salt (about 1 g).
- **Not enough data:** a product with fewer than 5 nutrients filled in can't be compared, so we don't call it "new" either.
- **No proof:** 316 rows have exactly the same numbers as another row, so the app always says "check the package".

### 4. Choosing the threshold: both sides of the trade-off

A strict setting misses copies, a loose one raises false alarms. The dietitian chooses **How strict?** (Easy / Normal / Strict), and the app shows both sides live.

- **Text file:** tested on the 117 known copies. Our old fixed rule found only 37% of them. The trained model finds **65 of 117** at Normal, with fewer false alarms (5.0% versus 5.8%). A paired test (McNemar) shows this is very unlikely to be luck (p < 0.001).
- **Numeric file:** there are no known copies, so we make 300 test copies: approved products typed in again, every number up to 5% off and rounded like on a real label. At Normal the app finds **82%** of them, with 29% false alarms. Many different foods simply have almost the same numbers.

### 5. Machine learning

- **Copies (text file):** a logistic regression, trained on the known copies and non-copies, and cross-validated (every pair is scored by a model that never saw it).
- **Shelves (both files):** 80% of the new products have no category. The app guesses one with a k-nearest-neighbour classifier: the 5 approved products with the most alike name (text file) or numbers (numeric file) vote. Tested on 400 approved products, the guess is right about 9 out of 10 times. It is shown as a guess, and the dietitian decides.
- The numeric file has no known copies, so there is nothing to train a copy model on. We test it with the test copies instead.

### 6. Completing missing nutritional values

- **Text file:** the app looks up every new product on Open Food Facts in the background (first by barcode, then by name and brand) and shows the values the next time the dietitian opens the app, with a link to the source. They are a proposal: the dietitian checks them.
- **Numeric file:** there is no name or barcode, so it can't be looked up online. We investigated calculating a missing energy value from protein, fat and carbs (4 / 9 / 4 kcal per gram). The formula is accurate (median error 1 kcal on 9,650 approved products), but none of the 11 new products without energy has all three, so it would not help. Borrowing values from a look-alike would invent numbers, so the dietitian fills them in from the package.

### 7. Is the product even possible?

- **Numbers:** more than 100 g of something per 100 g, more than 900 kcal, more sugar than carbs… These are flagged as "Numbers look wrong".
- **Barcodes:** every real barcode ends with a check digit. The app flags a wrong check digit, letters in a barcode, an unusual length and test entries. In the new text products it finds 5.

### 8. The app (Shiny)

One dashboard, made for a dietitian, inspired by food-diary apps: a progress ring, a list of products to check, one product at a time with three big buttons, and the app's tip marked with a star. Every part answers one question from our homework (Q1–Q9, see the diagram and `foodcheck/README.md`). The D3 histogram is also a filter, and a new product can be added (as if it were scanned) and is checked at once.

## Next steps

- Test the dashboard with someone who has never seen it, and remove what they don't use.
- A product the dietitian approves as "new" should become a comparison product for the others right away.

## The one thing to remember

Names alone are not enough to find duplicates. That is why we use the barcode, and why a model learns the weights from the products we know are copies.

The slides are in [`Slides/`](Slides/).
