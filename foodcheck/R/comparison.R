display_value <- function(value) {
  if (!length(value) || is.na(value) || value == "") return("\u2014")
  as.character(value)
}

nutrient_value <- function(value, nutrient) {
  if (!length(value) || is.na(value)) return("\u2014")
  unit <- switch(nutrient, energy = "kcal", sodium = "mg", "g")
  paste(format(round(value, 3), trim = TRUE, big.mark = ","), unit)
}

# evidence = same / close / different / unknown (or "" for rows that are only information)
text_comparison <- function(pending, active, sim, selected, online = NULL) {
  has_candidate <- nrow(active) == 1
  row <- function(label, field, evidence = "", detail = "") {
    c(label = label, field = field, pending = display_value(pending[[field]]),
      active = display_value(active[[field]]), evidence = evidence, detail = detail,
      online = if (is.null(online) || is.null(online[[field]]) || is.na(online[[field]])) "" else online[[field]])
  }
  likeness <- function(score) {
    if (!length(score) || is.na(score)) return(c("unknown", ""))
    c(if (score >= .8) "same" else if (score >= .5) "close" else "different", sprintf("%d%% alike", round(100 * score)))
  }
  name <- brand <- barcode <- category <- c("unknown", "")
  if (has_candidate) {
    name <- likeness(sim$name[pending$id, selected])
    brand <- likeness(sim$brand[pending$id, selected])
    if (length(pending$barcode_list[[1]]) && length(active$barcode_list[[1]])) {
      barcode <- if (sim$barcode[pending$id, selected]) c("same", "shared barcode") else c("different", "")
    }
    if (!"Uncategorised" %in% c(pending$cat_list[[1]], active$cat_list[[1]])) {
      category <- if (any(pending$cat_list[[1]] %in% active$cat_list[[1]])) c("same", "") else c("different", "")
    }
  }
  rbind(row("Name", "name", name[1], name[2]), row("French name", "remarks"),
        row("Brand", "brands", brand[1], brand[2]), row("Barcode", "barcode", barcode[1], barcode[2]),
        row("Category", "categories", category[1], category[2]), row("Recorded source", "bron"))
}

numeric_comparison <- function(pending, active) {
  rows <- lapply(NUM_FEATURES, function(field) {
    label <- if (field == "salt_filled") "Salt" else NUTRIENTS[[field]]
    p <- pending[[field]]
    a <- active[[field]]
    comparable <- length(a) && !is.na(a) && !is.na(p)
    gap <- if (comparable) abs(a - p) else NA
    evidence <- if (!comparable) "unknown" else if (gap == 0) "same"
      else if (gap <= max(.5, .05 * max(abs(a), abs(p)))) "close" else "different"
    c(label = label, pending = nutrient_value(p, field), active = nutrient_value(a, field),
      evidence = evidence, detail = if (comparable && gap > 0) paste("off by", nutrient_value(gap, field)) else "")
  })
  do.call(rbind, c(rows, list(c(label = "Category", pending = display_value(pending$categories),
                               active = display_value(active$categories), evidence = "", detail = ""))))
}

EVIDENCE_MARKS <- list(same = c("✓", "Same"), close = c("≈", "Close"),
                       different = c("✗", "Different"), unknown = c("—", "Can't tell"))

evidence_mark <- function(kind, detail = "") {
  if (!nzchar(kind)) return(NULL)
  m <- EVIDENCE_MARKS[[kind]]
  tagList(span(class = paste("mark", kind), span(class = "mark-icon", `aria-hidden` = "true", m[1]), m[2]),
          if (nzchar(detail)) span(class = "mark-detail", detail))
}

FILLABLE <- c("name", "brands", "barcode")

# online = TRUE adds a "Found online" column; an empty field of the new product gets a "Fill" button
comparison_body <- function(rows, numeric, online = FALSE, item_id = NULL) {
  tags$table(class = paste("cmp", if (online) "with-online"),
    tags$thead(tags$tr(
      tags$th(scope = "col", if (numeric) "Per 100 g" else "Field"),
      tags$th(scope = "col", "This new product"), tags$th(scope = "col", "In the database"),
      tags$th(scope = "col", "Same?"),
      if (online) tags$th(scope = "col", class = "online-head", "🌐 Found online")
    )),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      kind <- rows[i, "evidence"]
      field <- if ("field" %in% colnames(rows)) rows[i, "field"] else ""
      found <- if (online) rows[i, "online"] else ""
      can_fill <- online && field %in% FILLABLE && rows[i, "pending"] == "—" && nzchar(found)
      tags$tr(class = if (nzchar(kind)) paste0("row-", kind), tags$th(scope = "row", rows[i, "label"]),
              tags$td(if (can_fill) tags$button(type = "button", class = "btn btn-sm fill-button",
                  `data-fill-item` = item_id, `data-fill-field` = field, "← Fill from online")
                else rows[i, "pending"]),
              tags$td(rows[i, "active"]),
              tags$td(class = "evidence-cell", evidence_mark(kind, rows[i, "detail"])),
              if (online) tags$td(class = "online-cell", if (nzchar(found)) found else "—"))
    }))
  )
}

comparison_records <- function(pending, active) {
  record <- function(label, item) div(class = "record",
    span(class = "record-label", label),
    strong(if (nrow(item)) item$label else "No comparable candidate"),
    if (nrow(item) && !isTRUE(startsWith(item$label, paste0(item$id, " ")))) span(class = "hint mono", item$id)
  )
  div(class = "record-pair", record("Pending submission", pending), record("Active product", active))
}

candidate_button <- function(id, submission, selected, label = "Compare candidate") {
  tags$button(type = "button", class = "btn btn-outline-secondary candidate-choice",
    `data-candidate-id` = id, `data-submission-id` = submission,
    disabled = if (identical(id, selected)) NA else NULL,
    if (identical(id, selected)) "Comparing this candidate" else label)
}

valid_profile_value <- function(x) is.finite(x) & x >= 0 & x <= 100

profile_values <- function(pending, active) {
  fields <- PROFILE_FIELDS
  first <- unlist(pending[fields], use.names = FALSE)
  second <- unlist(active[fields], use.names = FALSE)
  valid <- valid_profile_value(first) & valid_profile_value(second)
  if (!any(valid)) return(NULL)
  labels <- c(NUTRIENTS, salt_filled = "Salt")
  data.frame(label = unname(labels[fields[valid]]), pending = first[valid], active = second[valid],
             delta = second[valid] - first[valid])
}

nutrient_profile <- function(values) {
  ticks <- seq(0, 100, by = 25)
  css_percent <- function(value) sprintf("%.4f%%", value)
  gaps <- abs(values$delta)
  largest <- max(gaps)
  highlighted <- gaps > 0 & abs(gaps - largest) < 1e-10
  insight <- if (!any(highlighted)) {
    p(class = "profile-insight profile-match", strong(if (nrow(values) == 1) "The plotted nutrient matches."
      else sprintf("All %d plotted nutrients match.", nrow(values))))
  } else {
    amount <- if (largest < 0.001) "<0.001 g" else nutrient_value(largest, "protein")
    p(class = "profile-insight", "Largest plotted difference",
      strong(paste(values$label[highlighted], collapse = ", ")),
      sprintf("\u00b7 %s per 100 g", amount))
  }
  div(class = "nutrient-profile",
    insight,
    p(class = "hint", "Shared nutrients on one scale in grams per 100 g. Energy and unavailable values are listed in the table."),
    div(class = "chart-legend", span(class = "legend-pending", "Pending"), span(class = "legend-active", "Active")),
    div(class = "profile-axis", `aria-hidden` = "true",
      lapply(ticks, function(tick) span(style = paste0("left:", css_percent(tick)), tick))),
    lapply(seq_len(nrow(values)), function(i) {
      x <- values$pending[i]
      y <- values$active[i]
      div(class = if (highlighted[i]) "profile-row largest-gap" else "profile-row",
        span(values$label[i]),
        div(class = "profile-track", `aria-hidden` = "true",
          span(class = "profile-range", style = sprintf("left:%s;width:%s",
            css_percent(min(x, y)), css_percent(abs(x - y)))),
          span(class = "profile-pending", style = paste0("left:", css_percent(x))),
          span(class = "profile-active", style = paste0("left:", css_percent(y)))),
        span(class = "profile-values", sprintf("%s / %s", format(x, trim = TRUE), format(y, trim = TRUE))))
    }))
}

# ---- How similar is it? One clear number, a word and the threshold line --------
similarity_word <- function(score, shared_code = FALSE) {
  if (shared_code) return("Same barcode")
  if (!is.finite(score)) return("Not comparable")
  if (score >= .95) "Almost identical" else if (score >= .8) "Very similar"
  else if (score >= .5) "Quite similar" else if (score >= .25) "A bit similar" else "Not similar"
}

similarity_meter <- function(score, cutoff, caption, shared_code = FALSE, note = NULL) {
  above <- isTRUE(score >= cutoff)
  tone <- if (shared_code || isTRUE(score == 1)) "maximum" else if (above) "above" else "below"
  pct <- function(x) sprintf("%d%%", round(100 * x))
  shown <- if (shared_code) 1 else score
  div(class = paste("similarity-meter", tone),
    div(class = "meter-top",
      span(class = "meter-num", pct(shown)),
      span(class = "meter-word", similarity_word(score, shared_code)),
      status_badge(if (above || shared_code) "At or above the threshold" else "Below the threshold",
                   if (above || shared_code) "verify" else "neutral")),
    div(class = "meter-bar", role = "img",
      `aria-label` = sprintf("Similarity %s, threshold %s", pct(shown), pct(cutoff)),
      span(class = "meter-fill", style = sprintf("width:%.1f%%", 100 * shown)),
      tags$i(class = "meter-line", style = sprintf("left:%.1f%%", 100 * cutoff)),
      span(class = "meter-line-label", style = sprintf("left:%.1f%%", 100 * cutoff),
           sprintf("Threshold %s", pct(cutoff)))),
    p(class = "meter-cap", caption),
    if (!is.null(note)) p(class = "meter-note", note))
}

# ---- Why this score? The score is a sum, so we show it as points per clue -------
# points are on a 0-100 scale for the rule; for the learned model 10 x log-odds,
# so the dashed line is exactly where the score reaches the threshold.
score_points <- function(parts, needed, words, max_points) {
  total <- sum(parts)
  scale <- 100 / max(max_points, needed, total, 1)
  above <- total >= needed
  need_r <- ceiling(needed)
  total_r <- if (above) max(round(total), need_r) else min(round(total), need_r - 1)
  div(class = "whybox",
    tags$h4(class = "evidence-title", "Why this score?"),
    p(class = "hint", sprintf("Every clue adds points. From %d points the product reaches the threshold.", need_r)),
    div(class = "pts-bar", `aria-hidden` = "true",
      lapply(names(parts), function(k) span(class = paste("pts-seg", paste0("p-", k)),
        style = sprintf("width:%.1f%%", scale * max(0, parts[[k]])))),
      tags$i(class = "pts-goal", style = sprintf("left:%.1f%%", scale * needed))),
    tags$ul(class = "pts-list", lapply(names(parts), function(k) tags$li(
      span(class = paste("pts-dot", paste0("p-", k))), span(class = "pts-word", words[[k]]),
      span(class = "pts-n", sprintf("%+d", round(parts[[k]])))))),
    div(class = paste("pts-total", if (above) "above" else "below"),
      sprintf("Total %d points \u00b7 needed %d \u2192 ", total_r, need_r),
      strong(if (above) "possible duplicate" else "looks new")))
}

text_clue_words <- function(name, brand, category) {
  c(name = if (name >= .8) "The names look a lot alike" else if (name >= .5) "The names look a bit alike" else "The names don't look alike",
    brand = if (is.na(brand)) "A brand is missing, so the name counts again" else if (brand >= .9) "Same brand"
            else if (brand >= .7) "The brands look a bit alike" else "Different brand",
    category = if (is.na(category)) "A category is missing" else if (isTRUE(category)) "Same category" else "Different category")
}

numeric_closeness <- function(pending, active) {
  close <- 0L; both <- 0L
  for (f in NUM_FEATURES) {
    a <- pending[[f]]; b <- active[[f]]
    if (!length(b) || is.na(a) || is.na(b)) next
    both <- both + 1L
    if (abs(a - b) <= max(.5, .05 * max(abs(a), abs(b)))) close <- close + 1L
  }
  c(close = close, both = both)
}
