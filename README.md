# FoodCheck · Team F8 — Validation of food products

A food diary app has a database of products. Products checked by a dietitian are `active = 1`.
When a user scans a product that is not in the database yet, it is added as not validated (`active = 0`).
Often such a "new" product already exists under a slightly different name
("Creamy Rasberry-Yogurt" is the same as "Yoghurt Creamy framboos").

**FoodCheck** is a Shiny dashboard that helps the dietitian decide, for every new product, one of three things:

| Choice | What happens |
|---|---|
| **Same product** | It is a copy: link it to the product in the database and reuse its values. |
| **New product** | It is genuinely new: validate it, with nutrition values looked up online. |
| **Wrong** | The data cannot be right (e.g. 320 g of protein per 100 g): reject it. |

The two Excel files (`text_food`, `numeric_food`) are **never merged**: each has its own definition of "similar".

## Run it

From the repository root, in R (≥ 4.2):

```r
install.packages(c("shiny", "bslib", "DT", "stringdist", "readxl", "httr2"))
shiny::runApp("foodcheck", port = 8765)
```

The first start compares every new product with every product in the database and saves the result in
`foodcheck/cache/` (about 25 s, once). After that the app starts in about 2 s. Only "Find nutrition online" needs internet.

## What is in the dashboard

- **Your progress**: how many products are checked (copies, new, rejected) and how many are still to do,
  split into possible copies, likely new and not enough data.
- **Suggested next step**: what to do first. It changes as you work (barcode copies → impossible values → …),
  with one-click actions such as *Link all to their match* or *Reject all*, always after a confirmation.
- **Review queue**: search, filters (behind the filter icon), category, and sorting (most similar, most urgent, …).
- **How sure is the app?**: histogram of the best-match scores with an adjustable threshold, a preview threshold,
  and *Can we trust it?* (known copies found, 95% confidence interval, false alarms, McNemar test).
- **Which categories have the most to check?** and **Do the numbers look wrong?**: click a bar to filter the queue.
- **Product review** (opens over the page): what the app noticed, how similar it is (score in %, a plain word,
  the threshold line and *Why this score?*), same or different field by field, other similar products,
  nutrition found online (with *Fill from online* for empty fields), and the three choices with the app's tip.
- **Data quality** page for both files.

More detail on the method, the files and the user questions (Q1–Q8): [foodcheck/README.md](foodcheck/README.md).
The reactive design is in [foodcheck/app_diagram.mmd](foodcheck/app_diagram.mmd).

## Main findings

- Names alone are not enough: with the fixed name-and-brand rule (threshold 0.80) only 19 of 54 known copies are found.
- A logistic regression that **learns** the weights of name, brand and category finds 35 of 54 (95% CI 51–77%)
  with 2.5% false alarms. It is clearly better (16 copies found only by the model, 0 only by the rule; McNemar p < 0.001).
- A shared barcode is the strongest clue: 11 new text products share a barcode with a product in the database.
- 122 of 152 new text products have no category, and some numeric products have impossible values.
