library(shiny)
library(DT)

for (file in list.files("R", full.names = TRUE)) source(file, local = TRUE, encoding = "UTF-8")

DEFAULT_DATASET <- "numeric"
MAX_CANDIDATES <- 25L
SCORE_BREAKS <- (0:20) / 20
LEARNED_THRESHOLD <- 0.35  # chosen on the cross-validated known copies (see train_text_model.R)
QUEUE_STATUSES <- c(above = "Above threshold", below = "Below threshold", insufficient = "Insufficient data")
# ---- Disk cache: the heavy work is done once and saved in cache/ -------------------
# The key includes the data and the code that produced it, so a change rebuilds it.
code_key <- function(files, extra = "") {
  unname(tools::md5sum(bytes = serialize(list(files, unname(tools::md5sum(files)), extra), NULL)))
}
cached <- function(name, key, expr) {
  dir.create("cache", showWarnings = FALSE)
  path <- file.path("cache", sprintf("%s_%s.rds", name, substr(key, 1, 12)))
  if (file.exists(path)) return(readRDS(path))
  old <- list.files("cache", pattern = paste0("^", name, "_.*[.]rds$"), full.names = TRUE)
  value <- expr
  unlink(old)
  saveRDS(value, path)
  value
}
DATA <- cached("data", code_key(c("data/text_food.xlsx", "data/numeric_food.xlsx", "R/clean.R")),
  list(text = load_text("data/text_food.xlsx"), numeric = load_numeric("data/numeric_food.xlsx")))
TEXT_MODEL <- if (file.exists("models/text_match.rds")) readRDS("models/text_match.rds")
SIM_CACHE <- new.env()
SIM_CODE <- c("R/similarity.R", "R/model.R", "R/clean.R", if (!is.null(TEXT_MODEL)) "models/text_match.rds")
# per pending text row: the fields the score uses (changes when a field is filled in)
row_sig <- function(d) {
  p <- d[d$active == 0, ]
  if (!"name" %in% names(p)) return(setNames(rep("", nrow(p)), p$id))
  setNames(paste(p$name, p$brands, p$barcode, p$remarks, p$categories, sep = ""), p$id)
}
sim_fingerprint <- function(d) paste(paste(d$id, d$active, collapse = "|"), paste(row_sig(d), collapse = "|"))
# re-score only some pending text rows against all active products (fast)
rescore_rows <- function(sim, r) {
  if (is.null(sim) || is.null(r)) return(sim)
  ids <- r$pending_ids
  cols <- match(sim$active_ids, r$active_ids)
  for (k in c("score", "name", "brand", "barcode", "category"))
    if (is.matrix(sim[[k]]) && is.matrix(r[[k]])) sim[[k]][ids, ] <- r[[k]][ids, cols, drop = FALSE]
  sim$best <- best_matches(sim)
  sim
}
# similarity of one dataset (+ the learned scores for text), from memory, disk, or computed
compute_similarity <- function(ds, d) {
  fingerprint <- sim_fingerprint(d)
  if (identical(SIM_CACHE[[ds]]$fingerprint, fingerprint)) return(SIM_CACHE[[ds]])
  # fast path: only pending products were decided (same active products) -> just drop their rows
  prev <- SIM_CACHE[[ds]]
  pending <- d$id[d$active == 0]
  if (!is.null(prev) && setequal(prev$baseline$active_ids, d$id[d$active == 1]) &&
      all(pending %in% prev$baseline$pending_ids)) {
    drop_rows <- function(sim) {
      if (is.null(sim)) return(NULL)
      keep <- sim$pending_ids %in% pending
      if (all(keep)) return(sim)
      n <- length(sim$pending_ids)
      for (k in names(sim)) if (is.matrix(sim[[k]]) && nrow(sim[[k]]) == n) sim[[k]] <- sim[[k]][keep, , drop = FALSE]
      sim$pending_ids <- sim$pending_ids[keep]
      sim$best <- best_matches(sim)
      sim
    }
    sig <- row_sig(d)
    changed <- if (is.null(prev$sig)) character() else names(sig)[sig != prev$sig[names(sig)]]
    fresh <- fresh_learned <- NULL
    if (length(changed)) {
      sub <- rbind(d[d$id %in% changed, ], d[d$active == 1, ])
      fresh <- text_similarity(sub)
      if (!is.null(prev$learned)) fresh_learned <- learned_similarity(fresh, sub, TEXT_MODEL)
    }
    entry <- list(fingerprint = fingerprint, sig = sig,
                  baseline = rescore_rows(drop_rows(prev$baseline), fresh),
                  learned = rescore_rows(drop_rows(prev$learned), fresh_learned))
    SIM_CACHE[[ds]] <- entry
    return(entry)
  }
  entry <- cached(paste0("sim_", ds), code_key(SIM_CODE, fingerprint), {
    sim <- if (ds == "text") text_similarity(d) else numeric_similarity(d)
    sim$best <- best_matches(sim)
    sim$known <- if (ds == "text") known_duplicate_scores(DATA$text) else numeric()
    learned <- if (ds == "text" && !is.null(TEXT_MODEL) && nrow(sim$score)) {
      l <- learned_similarity(sim, d, TEXT_MODEL); l$best <- best_matches(l); l
    }
    list(fingerprint = fingerprint, sig = row_sig(d), baseline = sim, learned = learned)
  })
  SIM_CACHE[[ds]] <- entry
  entry
}
# warm up at start-up, so switching dataset is instant
invisible(lapply(names(DATA), function(ds) compute_similarity(ds, DATA[[ds]])))

row_selection <- function(i) {
  if (length(i) && !is.na(i)) list(mode = "single", selected = i) else "single"
}
numeric_values <- function(row) setNames(vapply(names(NUTRIENTS), function(key) row[[key]], 0), names(NUTRIENTS))

server <- function(input, output, session) {
  store <- open_review_store()
  queue_revision <- function() sum(vapply(names(DATA), function(ds) {
    length(event_files(store, ds, "submission")) + length(event_files(store, ds, "review")) +
      length(event_files(store, ds, "fill"))
  }, 0L))
  queue_events <- reactivePoll(900, session, checkFunc = queue_revision, valueFunc = queue_revision)
  refresh <- reactiveVal(0L)
  proposal_tick <- reactiveVal(0L)
  lookup_message <- reactiveVal(NULL)
  selected_item <- reactiveVal(NULL)
  selected_candidate <- reactiveVal(NULL)
  selected_category <- reactiveVal(NULL)
  selected_score_bin <- reactiveVal(NULL)
  selected_quality_group <- reactiveVal(NULL)
  requested_item <- reactiveVal(NULL)
  review_open <- reactiveVal(FALSE)
  threshold <- reactiveVal(DEFAULT_THRESHOLD[[DEFAULT_DATASET]])
  awaiting_threshold <- reactiveVal(NULL)

  observeEvent(input$open_numeric, updateSelectInput(session, "dataset", selected = "numeric"))
  observeEvent(input$show_data_quality, updateTabsetPanel(session, "section", selected = "quality"))
  show_queue <- function() {
    if (!identical(input$section, "inbox")) updateTabsetPanel(session, "section", selected = "inbox")
    session$sendCustomMessage("foodcheck-jump", "queue")
  }
  set_chart_filters <- function(category = NULL, score_bin = NULL, quality = NULL) {
    selected_category(category)
    selected_score_bin(score_bin)
    selected_quality_group(quality)
  }
  open_filtered_queue <- function(filter = "all", category = NULL, score_bin = NULL, quality = NULL) {
    set_chart_filters(category, score_bin, quality)
    requested_item(NULL)
    updateTextInput(session, "queue_search", value = "")
    updateSelectInput(session, "queue_filter", selected = filter)
    show_queue()
  }
  close_case <- function() {
    review_open(FALSE)
    session$sendCustomMessage("foodcheck-review", FALSE)
  }
  observeEvent(input$review_closed, review_open(FALSE))

  data_sets <- reactive({
    refresh()
    queue_events()
    setNames(lapply(names(DATA), function(ds) {
      queue_data(DATA[[ds]], ds, load_queue_changes(store, ds))
    }), names(DATA))
  })
  db <- reactive(data_sets()[[req(input$dataset)]])
  learned <- reactive(input$dataset == "text" && identical(input$model_method, "learned") && !is.null(TEXT_MODEL))

  baseline_similarity <- reactive({
    ds <- req(input$dataset)
    d <- db()
    if (!identical(SIM_CACHE[[ds]]$fingerprint, sim_fingerprint(d)))
      withProgress(message = "Comparing pending products with active products", compute_similarity(ds, d))
    SIM_CACHE[[ds]]$baseline
  })
  learned_scores <- reactive({
    base <- baseline_similarity()
    req(input$dataset == "text", !is.null(TEXT_MODEL))
    SIM_CACHE$text$learned %||% base
  })
  similarity <- reactive({
    if (isTRUE(learned())) learned_scores() else baseline_similarity()
  })

  observeEvent(input$dataset, {
    if (review_open()) close_case()
    selected_item(NULL)
    selected_candidate(NULL)
    set_chart_filters()
    requested_item(NULL)
    lookup_message(NULL)
    reset_threshold()
    updateSelectInput(session, "queue_filter", choices = review_filters(input$dataset), selected = "all")
    updateTextInput(session, "queue_search", value = "")
  }, ignoreInit = TRUE, priority = 100)
  # Each method has its own default threshold: the learned score is a chance, not a 0-1 likeness.
  method_default <- function() {
    if (identical(input$dataset, "text") && identical(input$model_method, "learned") && !is.null(TEXT_MODEL))
      LEARNED_THRESHOLD else DEFAULT_THRESHOLD[[input$dataset]]
  }
  reset_threshold <- function() {
    target <- method_default()
    threshold(target)
    awaiting_threshold(if (isTRUE(all.equal(input$threshold, target))) NULL else target)
    updateSliderInput(session, "threshold", value = target)
    updateSliderInput(session, "scenario_threshold", value = target)
  }
  observeEvent(input$model_method, reset_threshold(), ignoreInit = TRUE)
  observeEvent(input$threshold, {
    waiting <- awaiting_threshold()
    if (is.null(waiting) || isTRUE(all.equal(input$threshold, waiting))) {
      awaiting_threshold(NULL)
      threshold(input$threshold)
    }
  })
  observeEvent(input$score_hist_threshold, {
    value <- min(1, max(0, round(input$score_hist_threshold, 2)))
    threshold(value)
    updateSliderInput(session, "threshold", value = value)
  })

  flagged <- reactive({
    f <- similarity()$best
    f$status <- ifelse(!f$comparable, QUEUE_STATUSES[["insufficient"]],
      ifelse(f$best_score >= threshold(), QUEUE_STATUSES[["above"]], QUEUE_STATUSES[["below"]]))
    f
  })

  # Q5. All totals are calculated from the selected dataset and current threshold.
  output$status_counts <- renderUI({
    f <- flagged()
    counts <- vapply(QUEUE_STATUSES, function(status) sum(f$status == status), 0L)
    if (input$dataset == "text" && counts[["insufficient"]] == 0) counts <- counts[c("above", "below")]
    barcode_count <- if (input$dataset == "text") sum(f$barcode_match & f$status == QUEUE_STATUSES[["above"]])
    queue_flow(counts, threshold(), barcode_count, done = done_counts())
  })
  # Q5. Reviews already saved for this dataset, by outcome (latest decision per product).
  done_counts <- reactive({
    refresh()
    queue_events()
    events <- load_queue_changes(store, req(input$dataset))
    reviews <- which(events$kind == "review")
    outcome <- vapply(events$value[reviews], `[[`, "", "outcome")
    latest <- !duplicated(events$item[reviews], fromLast = TRUE)
    vapply(c(duplicate = "duplicate", new = "new", reject = "reject"),
           function(k) sum(outcome[latest] == k), 0L)
  })
  # Q5. Suggested next step: changes with the work that is left (re-computed after every decision)
  suggestion <- reactive({
    f <- flagged()
    n_of <- function(x) length(x)
    plural <- function(n, one, many) if (n == 1) one else many
    if (input$dataset == "text") {
      bc <- f$id[f$barcode_match]
      if (n_of(bc)) return(list(tone = "match", show = "barcode", ids = bc, bulk = "link",
        title = sprintf("%d %s a barcode with a product in the database", n_of(bc), plural(n_of(bc), "product shares", "products share")),
        text = "A shared barcode means the same product, so these are almost certainly copies.",
        bulk_label = sprintf("Link %s to %s match", plural(n_of(bc), "it", sprintf("all %d", n_of(bc))), plural(n_of(bc), "its", "their"))))
    } else {
      q <- numeric_flags()
      imp <- unique(q$id[q$severity == "Impossible"])
      if (n_of(imp)) return(list(tone = "invalid", show = "impossible", ids = imp, bulk = "reject",
        title = sprintf("%d %s impossible values", n_of(imp), plural(n_of(imp), "product has", "products have")),
        text = "For example more than 100 g of protein per 100 g. Fix the values from the label, or reject them all at once.",
        bulk_label = sprintf("Reject %s", plural(n_of(imp), "it", sprintf("all %d", n_of(imp))))))
      few <- f$id[!f$comparable]
      if (n_of(few)) return(list(tone = "verify", show = "insufficient", ids = few,
        title = sprintf("%d %s too few nutrient values", n_of(few), plural(n_of(few), "product has", "products have")),
        text = "With fewer than 5 values the app can't compare them. Complete them from the label."))
    }
    above <- f$id[f$comparable & f$status == QUEUE_STATUSES[["above"]]]
    if (n_of(above)) return(list(tone = "verify", show = "above", ids = above,
      title = sprintf("%d possible %s", n_of(above), plural(n_of(above), "copy", "copies")),
      text = "They reach the threshold but are not certain. Check them one by one, highest score first."))
    below <- f$id[f$comparable & f$status == QUEUE_STATUSES[["below"]]]
    if (n_of(below)) return(list(tone = "same", show = "below", ids = below,
      title = sprintf("%d %s new", n_of(below), plural(n_of(below), "product looks", "products look")),
      text = if (input$dataset == "text") "Look up their nutrition online, then validate them as new."
             else "Check the values against the label, then validate them as new."))
    list(tone = "done", title = "All done!", text = "There is nothing left to check in this dataset.")
  })
  output$priority_action <- renderUI({
    s <- suggestion()
    n <- length(s$ids)
    div(class = paste("priority-action", s$tone),
      span(class = "area-label", "Suggested next step"),
      tags$h2(s$title), p(s$text),
      if (n) div(class = "priority-buttons",
        actionButton("focus_priority", if (n == 1) "Show it" else sprintf("Show these %d", n), class = "btn-sm priority-button"),
        if (!is.null(s$bulk)) actionButton("bulk_open", s$bulk_label, class = "btn-sm btn-outline-secondary bulk-button")))
  })
  observeEvent(input$focus_priority, {
    s <- suggestion()
    switch(s$show %||% "",
      impossible = open_filtered_queue(quality = list(issue = "Impossible")),
      barcode = open_filtered_queue("barcode"),
      insufficient = , above = , below = open_filtered_queue(s$show))
  })
  # Bulk action: link every barcode copy / reject every impossible product, after a confirmation
  bulk_plan <- reactiveVal(NULL)
  observeEvent(input$bulk_open, {
    s <- suggestion()
    req(!is.null(s$bulk), length(s$ids))
    d <- db()
    label <- function(id) d$label[match(id, d$id)]
    if (s$bulk == "link") {
      bc <- similarity()$barcode
      match_id <- vapply(s$ids, function(id) colnames(bc)[which(bc[id, ])[1]], "")
      items <- lapply(seq_along(s$ids), function(i) tags$li(strong(label(s$ids[i])), " \u2192 ", label(match_id[i])))
    } else {
      match_id <- NULL
      items <- lapply(s$ids, function(id) tags$li(strong(label(id)), " \u2014 ",
        paste(unique(numeric_flags()$issue[numeric_flags()$id == id & numeric_flags()$severity == "Impossible"]), collapse = "; ")))
    }
    bulk_plan(list(type = s$bulk, dataset = input$dataset, ids = s$ids, match = match_id))
    showModal(modalDialog(
      title = if (s$bulk == "link") sprintf("Link %d products to their barcode match?", length(s$ids))
              else sprintf("Reject %d products with impossible values?", length(s$ids)),
      p(if (s$bulk == "link") "Each new product is saved as a copy of the product in the database with the same barcode."
        else "Each product is saved as rejected, with the reason \u201cimpossible nutrient values\u201d."),
      tags$ul(class = "bulk-list", items),
      footer = tagList(modalButton("Cancel"),
        actionButton("bulk_confirm", if (s$bulk == "link") "Link all" else "Reject all",
          class = if (s$bulk == "link") "btn-primary" else "btn-danger"))))
  })
  observeEvent(input$bulk_confirm, {
    plan <- req(bulk_plan())
    ds <- plan$dataset
    records <- load_queue_changes(store, ds)
    done <- 0L
    for (i in seq_along(plan$ids)) {
      value <- list(outcome = if (plan$type == "link") "duplicate" else "reject")
      if (plan$type == "link") {
        value$candidate <- plan$match[i]
        canonical <- which(records$item == plan$match[i] & records$kind == "review")
        if (length(canonical)) value$values <- records$value[[canonical[1]]]$values
      } else value$reason <- "Impossible nutrient values (bulk reject)"
      if (isTRUE(write_event(store, ds, plan$ids[i], "review", value))) done <- done + 1L
    }
    bulk_plan(NULL)
    removeModal()
    refresh(refresh() + 1L)
    showNotification(sprintf("%d %s saved.", done, if (done == 1) "decision" else "decisions"), type = "message")
  })

  # Q4. The selected category filters the queue. Each product counts once per category.
  category_stats <- reactive({
    d <- db()
    missing <- if (input$dataset == "numeric") {
      q <- numeric_flags()
      unique(q$id[q$severity == "Missing"])
    } else character()
    data <- data.frame(category = unlist(d$cat_list), active = rep(d$active, lengths(d$cat_list)),
                       incomplete = rep(d$id %in% missing, lengths(d$cat_list)))
    s <- aggregate(cbind(pending = active == 0, active = active == 1, missing = incomplete) ~ category, data, sum)
    s$share <- s$pending / (s$pending + s$active)
    s <- s[s$pending > 0, ]
    key <- if (identical(input$sort_by, "proportion")) s$share else s$pending
    s[order(-key, s$category), ]
  })
  output$uncat_note <- renderUI({
    u <- subset(category_stats(), category == "Uncategorised")
    if (nrow(u)) p(class = "hint", actionLink("show_uncat", sprintf("%d without a category", u$pending)),
      if (input$dataset == "numeric") sprintf("\u00b7 %d with missing nutrients", u$missing))
  })
  output$category_bar <- renderD3({
    s <- subset(category_stats(), category != "Uncategorised")
    if (!isTRUE(input$all_categories)) s <- head(s, 4)
    list(cat = I(s$category), pending = I(s$pending), active = I(s$active), prop = I(s$share),
         missing = I(if (input$dataset == "numeric") s$missing else numeric()),
         sort_by = input$sort_by, selected = selected_category())
  })
  observeEvent(input$show_uncat, open_filtered_queue(category = "Uncategorised"))
  observeEvent(input$category_bar_click, {
    id <- input$category_bar_click
    if (isTRUE(id %in% category_stats()$category)) {
      open_filtered_queue(category = if (!identical(id, selected_category())) id)
    }
  })
  quality_group_label <- function(group) {
    label <- unname(QUALITY_LABELS[[group$issue]])
    if (is.null(group$nutrient)) paste(label, "values")
    else paste(label, tolower(NUTRIENTS[[group$nutrient]]))
  }
  output$queue_chip <- renderUI({
    bin <- selected_score_bin()
    group <- selected_quality_group()
    label <- selected_category()
    if (!is.null(bin)) label <- if (bin == 0L) "Scores below 0.75" else
      sprintf("Scores %.2f to %s%.2f", SCORE_BREAKS[bin],
        if (bin < length(SCORE_BREAKS) - 1L) "<" else "", SCORE_BREAKS[bin + 1L])
    if (!is.null(group)) label <- quality_group_label(group)
    if (!is.null(label)) span(class = "chip", label, actionLink("clear_chart_filter", "Clear"))
  })
  observeEvent(input$clear_chart_filter, set_chart_filters())
  observeEvent(input$queue_flow_click, {
    filter <- input$queue_flow_click
    valid <- c("all", if (input$dataset == "text") "barcode", names(QUEUE_STATUSES))
    if (isTRUE(filter %in% valid)) open_filtered_queue(filter)
  })

  case_issues <- reactive({
    if (input$dataset != "numeric") return(NULL)
    subset(numeric_flags(), id == selected_item())
  })
  strongest_issue <- reactive({
    issues <- case_issues()
    if (nrow(issues %||% data.frame())) as.character(issues$severity[1])
  })

  # Q1. Keep the highest score first, even when a category or threshold filter is active.
  pending_view <- reactive({
    d <- db()
    f <- flagged()
    product <- d[match(f$id, d$id), ]
    f$product <- product$label
    issues <- if (input$dataset == "numeric") numeric_flags() else NULL
    f$quality <- if (is.null(issues)) rep(NA_character_, nrow(f)) else
      as.character(issues$severity[match(f$id, issues$id)])
    if (!is.null(selected_category())) {
      keep <- vapply(product$cat_list, function(cats) selected_category() %in% cats, logical(1))
      f <- f[keep, ]
    }
    bin <- selected_score_bin()
    if (!is.null(bin)) {
      scores <- histogram_cases()
      keep <- if (bin == 0L) scores$best_score < .75 else scores$bin == bin
      f <- f[f$id %in% scores$id[keep], ]
    }
    group <- selected_quality_group()
    if (!is.null(group)) {
      matching <- issues$severity == group$issue
      if (!is.null(group$nutrient)) matching <- matching & issues$nutrient == group$nutrient
      f <- f[f$id %in% issues$id[matching], ]
    }
    filter <- input$queue_filter %||% "all"
    if (filter %in% names(QUEUE_STATUSES)) f <- f[f$status == QUEUE_STATUSES[[filter]], ]
    if (filter == "barcode") f <- f[f$barcode_match, ]
    if (filter == "issues") f <- f[!is.na(f$quality), ]
    product <- d[match(f$id, d$id), ]
    f$brand <- if ("brands" %in% names(product)) product$brands else NA_character_
    f$category <- product$categories
    f$best_label <- d$label[match(f$best_id, d$id)]
    query <- trimws(input$queue_search %||% "")
    if (nzchar(query)) f <- f[grepl(tolower(query), tolower(paste(f$product, f$id, f$brand, f$category, f$best_label)), fixed = TRUE), ]
    # one priority number per row = the same order as the "Review signal" labels
    f$priority <- ifelse(f$quality %in% "Impossible", 1, ifelse(f$barcode_match, 2, ifelse(!is.na(f$quality), 3,
      ifelse(f$status == QUEUE_STATUSES[["above"]], 4, ifelse(!f$comparable, 5, 6)))))
    score <- ifelse(is.na(f$best_score), -1, f$best_score)
    key <- switch(input$queue_sort %||% "score_desc",
      score_asc = order(ifelse(is.na(f$best_score), 2, f$best_score), f$id),
      name = order(tolower(f$product), f$id),
      category = order(is.na(f$category), tolower(f$category), -score),
      priority = order(f$priority, -score, f$id),
      order(-score, f$id))
    f[key, ]
  })
  # Category dropdown of the queue = the same filter as clicking a bar in the category chart
  observe({
    d <- db()
    pending <- d[d$active == 0, ]
    counts <- sort(table(unlist(pending$cat_list)), decreasing = TRUE)
    counts <- c(counts[names(counts) != "Uncategorised"], counts[names(counts) == "Uncategorised"])
    labels <- sprintf("%s (%d)", ifelse(names(counts) == "Uncategorised", "Without a category", names(counts)), as.integer(counts))
    updateSelectInput(session, "queue_category", choices = c("All categories" = "", setNames(names(counts), labels)),
                      selected = isolate(selected_category()) %||% "")
  })
  observeEvent(selected_category(), {
    if (!identical(input$queue_category %||% "", selected_category() %||% ""))
      updateSelectInput(session, "queue_category", selected = selected_category() %||% "")
  }, ignoreNULL = FALSE)
  observeEvent(input$queue_category, {
    value <- if (nzchar(input$queue_category)) input$queue_category
    if (!identical(value, selected_category())) selected_category(value)
  }, ignoreInit = TRUE)
  select_item <- function(id) {
    if (identical(id, selected_item())) return(invisible(NULL))
    selected_item(id)
    selected_candidate(if (length(id)) flagged()$best_id[match(id, flagged()$id)] else NULL)
    lookup_message(NULL)
  }
  open_pending_case <- function(id) {
    if (!isTRUE(id %in% flagged()$id)) return()
    select_item(id)
    review_open(TRUE)
    session$sendCustomMessage("foodcheck-review", id)
  }
  observeEvent(pending_view()$id, {
    items <- pending_view()$id
    requested <- requested_item()
    if (length(requested)) {
      requested_item(NULL)
      open_pending_case(requested)
    }
    if (review_open()) {
      if (isTRUE(selected_item() %in% flagged()$id)) return()
      close_case()
    }
    if (!length(items)) select_item(NULL)
    else if (!isTRUE(selected_item() %in% items)) select_item(items[[1]])
  }, ignoreNULL = FALSE, priority = 10)
  output$has_selection <- reactive(!is.null(selected_item()))
  outputOptions(output, "has_selection", suspendWhenHidden = FALSE)
  # number of active filters, shown on the filter icon
  output$filter_count <- renderUI({
    n <- sum(!identical(input$queue_filter %||% "all", "all"), nzchar(input$queue_category %||% ""),
             !identical(input$queue_sort %||% "score_desc", "score_desc"))
    if (n) span(class = "filter-count", n)
  })
  output$queue_summary <- renderUI({
    total <- nrow(flagged())
    shown <- nrow(pending_view())
    p(class = "hint queue-summary", if (shown == total) sprintf("%d awaiting review", total)
      else sprintf("%d of %d awaiting review", shown, total))
  })
  output$pending_table <- renderDT({
    v <- pending_view()
    signals <- vapply(seq_len(nrow(v)), function(i) {
      label <- if (v$quality[i] %in% "Impossible") "Invalid values"
        else if (v$barcode_match[i]) "Barcode match"
        else if (!v$comparable[i]) "More data needed"
        else if (!is.na(v$quality[i])) "Check nutrition"
        else if (v$status[i] == "Above threshold") {
          if (input$dataset == "text") "Possible duplicate" else "Similar profile"
        } else "Likely new"
      tone <- switch(label, "Invalid values" = "invalid", "Barcode match" = "match", "Likely new" = "neutral", "verify")
      as.character(status_badge(label, tone))
    }, "")
    products <- vapply(seq_len(nrow(v)), function(i) as.character(tags$button(
      type = "button", class = "btn btn-link inbox-open", `data-review-id` = v$id[i],
      `aria-haspopup` = "dialog", `aria-controls` = "case", v$product[i])), "")
    sub <- vapply(seq_len(nrow(v)), function(i) {
      bits <- v$category[i]; bits <- bits[!is.na(bits) & nzchar(bits)]
      if (length(bits)) as.character(span(class = "queue-sub", paste(bits, collapse = " · "))) else ""
    }, "")
    products <- paste0(products, sub)
    cutoff <- threshold()
    scores <- vapply(v$best_score, function(score) {
      if (!is.finite(score)) return(as.character(span(class = "hint", "—")))
      as.character(span(class = paste("score-pct", if (score == 1) "maximum" else if (score >= cutoff) "above" else "below"),
        sprintf("%d%%", round(100 * score)), span(class = "score-word", similarity_word(score))))
    }, "")
    best <- ifelse(is.na(v$best_label), "—", htmltools::htmlEscape(v$best_label))
    shown <- data.frame(Product = products, `Best match in the database` = best,
      `How similar?` = scores, `Review signal` = signals, check.names = FALSE)
    datatable(shown, rownames = FALSE, escape = FALSE, fillContainer = FALSE, selection = "none",
      options = list(pageLength = 5, lengthMenu = c(5, 10, 25, 50), dom = "t<'queue-pagination'lip>",
        pagingType = "simple", ordering = FALSE,
        language = list(emptyTable = "No submissions match your filters.", info = "_START_–_END_ of _TOTAL_", infoEmpty = "0 submissions",
          lengthMenu = "Show _MENU_")))
  })
  observeEvent(input$open_submission, {
    id <- input$open_submission
    if (!is.character(id) || length(id) != 1L || !(id %in% pending_view()$id)) return()
    open_pending_case(id)
  })

  # Q8. Numeric pairs with insufficient overlap are ineligible even at a threshold of zero.
  ranked_candidates <- reactive({
    id <- req(selected_item())
    sim <- similarity()
    req(id %in% sim$pending_ids)
    s <- sim$score[id, ]
    eligible <- if (input$dataset == "numeric") sim$shared[id, ] >= MIN_SHARED else rep(TRUE, length(s))
    s <- s[eligible]
    ids <- head(order(s, decreasing = TRUE), MAX_CANDIDATES)
    list(top = data.frame(id = as.character(names(s)[ids]), score = unname(s[ids])), scores = s)
  })
  candidates <- reactive({
    ranked <- ranked_candidates()
    list(top = head(ranked$top, 10L),
         above = sum(ranked$scores >= threshold()))
  })
  observeEvent(candidates()$top$id, {
    ids <- candidates()$top$id
    if (!isTRUE(selected_candidate() %in% ids)) {
      selected_candidate(if (length(ids)) ids[[1]] else NA_character_)
    }
  }, ignoreNULL = FALSE, priority = 5)
  output$match_summary <- renderUI({
    if (is.null(selected_item())) return(p(class = "hint", "Choose a pending product."))
    c <- candidates()
    if (!nrow(c$top)) return(p(class = "hint", if (input$dataset == "numeric")
      "A candidate needs at least five shared nutrients."))
    p(class = "others-summary", strong(c$above), sprintf("%s in the database %s the threshold of %d%%.",
      if (c$above == 1L) "product" else "products", if (c$above == 1L) "reaches" else "reach", round(100 * threshold())))
  })
  output$has_alternate_matches <- reactive({
    !is.null(selected_item()) && nrow(ranked_candidates()$top) > 1L
  })
  outputOptions(output, "has_alternate_matches", suspendWhenHidden = FALSE)

  # Q8. Other similar products as a dropdown: name, % and a plain word for each
  observe({
    t <- candidates()$top
    d <- db()
    cutoff <- threshold()
    shared <- if (input$dataset == "numeric") similarity()$shared[selected_item(), t$id]
    labels <- vapply(seq_len(nrow(t)), function(i) paste0(
      d$label[match(t$id[i], d$id)], "  —  ", round(100 * t$score[i]), "% · ", similarity_word(t$score[i]),
      if (t$score[i] >= cutoff) " · above the threshold" else "",
      if (length(shared)) sprintf(" · %d of %d nutrients", shared[i], length(NUM_FEATURES)) else ""), "")
    updateSelectInput(session, "candidate_pick", choices = setNames(t$id, labels),
                      selected = isolate(selected_candidate()))
  })
  observeEvent(selected_candidate(), {
    if (!identical(input$candidate_pick, selected_candidate()))
      updateSelectInput(session, "candidate_pick", selected = selected_candidate())
  }, ignoreNULL = TRUE)
  observeEvent(input$candidate_pick, {
    id <- input$candidate_pick
    if (isTRUE(id %in% candidates()$top$id) && !identical(id, selected_candidate())) selected_candidate(id)
  }, ignoreInit = TRUE)

  # Q7. Quality always uses the numeric workbook and is independent of the model threshold.
  numeric_flags <- reactive(quality_issues(data_sets()$numeric))
  quality_chart_counts <- reactive(quality_overview(numeric_flags()))
  output$dashboard_quality <- renderUI({
    counts <- quality_chart_counts()
    if (!nrow(counts)) return(p(class = "hint", "No flagged nutrient values."))
    group <- selected_quality_group()
    div(class = "dashboard-quality-list", lapply(colnames(counts), function(issue) {
      by_nutrient <- sort(counts[, issue], decreasing = TRUE)
      nutrients <- head(names(by_nutrient)[by_nutrient > 0], 2)
      lapply(nutrients, function(nutrient) {
        value <- unname(by_nutrient[[nutrient]])
        row <- list(issue = issue, nutrient = nutrient)
        tags$button(type = "button", class = paste("dashboard-quality-bar", QUALITY_TONES[[issue]]),
          `data-queue-nutrient` = nutrient, `data-queue-issue` = issue,
          `aria-label` = sprintf("%s, %d %s", quality_group_label(row), value, if (value == 1) "submission" else "submissions"),
          `aria-pressed` = if (identical(group, row)) "true" else "false",
          span(class = "dashboard-quality-label", quality_group_label(row)),
          span(class = "quality-track", `aria-hidden` = "true",
            span(style = sprintf("width:%.3f%%", value / max(counts) * 100))),
          span(class = "quality-value", value))
      })
    }))
  })
  observeEvent(input$queue_quality_click, {
    choice <- input$queue_quality_click
    counts <- quality_chart_counts()
    if (!identical(input$dataset, "numeric") ||
        !isTRUE(choice$nutrient %in% rownames(counts)) || !isTRUE(choice$issue %in% colnames(counts)) ||
        !is.character(choice$nutrient) || !is.character(choice$issue) ||
        !counts[choice$nutrient, choice$issue]) return()
    group <- list(issue = choice$issue, nutrient = choice$nutrient)
    open_filtered_queue(quality = if (!identical(group, selected_quality_group())) group)
  })
  output$quality_overview <- renderUI({
    counts <- quality_chart_counts()
    if (!nrow(counts)) return(p(class = "hint", "No nutrient issues found in pending submissions."))
    chart_max <- max(counts)
    tags$table(class = "quality-chart",
      tags$caption(sprintf(paste("Choose a bar to see its submissions.",
        "Bars share a 0\u2013%d submission scale. A submission can appear under more than one issue."), chart_max)),
      tags$thead(tags$tr(tags$th(scope = "col", "Nutrient"),
        lapply(names(QUALITY_LABELS), function(issue) tags$th(scope = "col",
          class = QUALITY_TONES[[issue]], QUALITY_LABELS[[issue]])))),
      tags$tbody(lapply(rownames(counts), function(nutrient) tags$tr(
        tags$th(scope = "row", NUTRIENTS[[nutrient]]),
        lapply(colnames(counts), function(issue) {
          value <- counts[nutrient, issue]
          tags$td(if (value == 0) span(class = "quality-zero", 0) else
            tags$button(type = "button", class = paste("quality-bar", QUALITY_TONES[[issue]]),
              `data-quality-nutrient` = nutrient, `data-quality-issue` = issue,
              `aria-label` = sprintf("%s, %s, %d %s", NUTRIENTS[[nutrient]],
                QUALITY_LABELS[[issue]], value, if (value == 1) "submission" else "submissions"),
              `aria-pressed` = if (identical(input$nutrient, nutrient) &&
                identical(input$quality_issue, issue)) "true" else "false",
              span(class = "quality-track", `aria-hidden` = "true",
                span(style = sprintf("width:%.3f%%", value / chart_max * 100))),
              span(class = "quality-value", value)))
        })))))
  })
  observeEvent(input$quality_bar_click, {
    choice <- input$quality_bar_click
    counts <- quality_chart_counts()
    if (!identical(input$dataset, "numeric") ||
        !is.character(choice$nutrient) || length(choice$nutrient) != 1L ||
        !is.character(choice$issue) || length(choice$issue) != 1L ||
        !choice$nutrient %in% rownames(counts) || !choice$issue %in% colnames(counts) ||
        counts[choice$nutrient, choice$issue] == 0) return()
    updateSelectInput(session, "nutrient", selected = choice$nutrient)
    updateSelectInput(session, "quality_issue", selected = choice$issue)
    session$sendCustomMessage("foodcheck-jump", "quality-results")
  })
  quality_flags <- reactive({
    q <- numeric_flags()
    if (isTRUE(input$nutrient != "all")) q <- q[q$nutrient == input$nutrient, ]
    if (isTRUE(input$quality_issue != "all")) q <- q[q$severity == input$quality_issue, ]
    q
  })
  output$quality_counts <- renderUI({
    q <- quality_flags()
    count <- length(unique(q$id))
    p(class = "hint", sprintf("%d %s", count, if (count == 1) "submission" else "submissions"))
  })
  output$quality_table <- renderDT({
    q <- quality_flags()
    shown <- data.frame(`Product ID` = q$id, Nutrient = unname(NUTRIENTS[q$nutrient]),
      Value = vapply(seq_len(nrow(q)), function(i) nutrient_value(q$value[i], q$nutrient[i]), ""),
      Reason = q$issue, Flag = vapply(as.character(q$severity), function(flag) {
        as.character(status_badge(QUALITY_LABELS[[flag]], QUALITY_TONES[[flag]]))
      }, ""), check.names = FALSE)
    datatable(shown, rownames = FALSE, escape = -5, fillContainer = FALSE, selection = "single", callback = keyboard_rows(),
      options = list(dom = "ftp", pageLength = 10, order = list(), scrollX = TRUE,
                     language = list(emptyTable = "No submissions match these filters.")))
  })
  observeEvent(input$quality_table_rows_selected, {
    if (input$dataset != "numeric") return()
    q <- quality_flags()
    row <- input$quality_table_rows_selected
    if (length(row) == 1 && row %in% seq_len(nrow(q))) {
      open_pending_case(q$id[[row]])
      selectRows(dataTableProxy("quality_table"), NULL)
    }
  })

  # Q7 for the text file: missing or odd product details
  text_flags <- reactive(text_quality_issues(data_sets()$text))
  output$text_quality_overview <- renderUI({
    q <- text_flags()
    counts <- vapply(names(TEXT_ISSUES), function(k) sum(q$issue == k), 0L)
    top <- max(counts, 1)
    div(class = "dashboard-quality-list text-quality-list", lapply(names(TEXT_ISSUES), function(k)
      tags$button(type = "button", class = paste("dashboard-quality-bar", TEXT_ISSUE_TONES[[k]]),
        `data-text-issue` = k, disabled = if (!counts[[k]]) NA,
        `aria-pressed` = if (identical(input$text_issue, k)) "true" else "false",
        span(class = "dashboard-quality-label", TEXT_ISSUES[[k]]),
        span(class = "quality-track", `aria-hidden` = "true", span(style = sprintf("width:%.1f%%", 100 * counts[[k]] / top))),
        span(class = "quality-value", counts[[k]]))))
  })
  observeEvent(input$text_issue_click, {
    k <- input$text_issue_click
    if (k %in% names(TEXT_ISSUES)) updateSelectInput(session, "text_issue",
      selected = if (identical(input$text_issue, k)) "all" else k)
  })
  text_quality_rows <- reactive({
    q <- text_flags()
    if (isTRUE(input$text_issue != "all")) q <- q[q$issue == input$text_issue, ]
    q
  })
  output$text_quality_counts <- renderUI({
    n <- length(unique(text_quality_rows()$id))
    p(class = "hint", sprintf("%d %s", n, if (n == 1) "product" else "products"))
  })
  output$text_quality_table <- renderDT({
    q <- text_quality_rows()
    d <- data_sets()$text
    r <- d[match(q$id, d$id), ]
    shown <- data.frame(Product = r$label, Barcode = ifelse(is.na(r$barcode), "—", r$barcode),
      Issue = vapply(q$issue, function(k) as.character(status_badge(TEXT_ISSUES[[k]], TEXT_ISSUE_TONES[[k]])), ""),
      check.names = FALSE)
    datatable(shown, rownames = FALSE, escape = -3, selection = "single", callback = keyboard_rows(),
      options = list(dom = "tp", pageLength = 10, ordering = FALSE,
                     language = list(emptyTable = "No products with this issue.")))
  })
  observeEvent(input$text_quality_table_rows_selected, {
    q <- text_quality_rows()
    row <- input$text_quality_table_rows_selected
    if (input$dataset == "text" && length(row) == 1 && row %in% seq_len(nrow(q))) {
      open_pending_case(q$id[[row]])
      selectRows(dataTableProxy("text_quality_table"), NULL)
    }
  })

  # Q2. A product can still be inspected when there is no comparable candidate.
  comparison <- reactive({
    d <- db()
    id <- req(selected_item())
    p <- d[d$id == id, ]
    req(nrow(p) == 1)
    candidate <- selected_candidate()
    sim <- similarity()
    has_match <- length(candidate) == 1 && isTRUE(candidate %in% sim$active_ids) &&
      id %in% sim$pending_ids
    a <- d[d$id %in% if (has_match) candidate else character(), ]
    list(pending = p, active = a, sim = sim, has_match = has_match, candidate = candidate,
         score = if (has_match) sim$score[id, candidate] else NA_real_)
  })
  comparison_profile <- reactive({
    if (!identical(input$dataset, "numeric") || is.null(selected_item())) return(NULL)
    x <- comparison()
    if (x$has_match) profile_values(x$pending, x$active)
  })
  output$match_context <- renderUI({
    x <- comparison()
    numeric <- identical(input$dataset, "numeric")
    item <- x$pending
    shared_code <- !numeric && x$has_match && x$sim$barcode[item$id, x$candidate]
    codes <- if (shared_code) intersect(item$barcode_list[[1]], x$active$barcode_list[[1]])
    tagList(
      p(class = "hint review-objective", if (x$has_match) "Check whether the two records describe the same product."
        else "Review the values available for this submission."),
      comparison_records(item, x$active),
      if (x$has_match) {
        above <- candidates()$above
        others <- max(0L, above - isTRUE(x$score >= threshold()))
        close <- if (numeric) numeric_closeness(item, x$active)
        similarity_meter(x$score, threshold(), shared_code = shared_code,
          caption = if (shared_code) "A shared barcode means the same product."
            else if (numeric) sprintf("How alike the nutrient values are · %d of %d nutrients are (almost) the same",
              close[["close"]], close[["both"]])
            else if (learned()) "Chance that it is the same product (learned ranking)"
            else "How alike the name and brand are (name and brand rules)",
          note = if (others > 0) sprintf("%d other active %s also at or above the threshold.",
            others, if (others == 1) "product is" else "products are") else "No other active product reaches the threshold.")
      },
      if (x$has_match && (numeric || length(codes))) div(class = "match-metadata",
        if (numeric) span(sprintf("%d of %d nutrients compared",
          x$sim$shared[item$id, x$candidate], length(NUM_FEATURES))),
        if (length(codes)) span("Shared barcode", strong(class = "mono", paste(codes, collapse = " / ")))))
  })
  output$nutrient_chart <- renderUI({
    values <- comparison_profile()
    if (!is.null(values)) nutrient_profile(values)
  })
  output$compare_table <- renderUI({
    if (is.null(selected_item())) return(p(class = "empty-case", "Choose a submission from the queue to begin."))
    x <- comparison()
    numeric <- input$dataset == "numeric"
    item <- x$pending
    shared_code <- !numeric && x$has_match && x$sim$barcode[item$id, x$candidate]
    label_check <- if (numeric) "Check the submitted amounts and units against the product label."
      else "Check the name, brand, and pack size on the product label."
    signal <- if (identical(strongest_issue(), "Impossible")) {
      c("Invalid values", "invalid", "Use the product label to correct the flagged values below.")
    } else if (!x$has_match) {
      c("More data needed", "verify", "Use the product label to fill in missing values before validating.")
    } else if (length(strongest_issue())) {
      c("Check nutrition", "verify", "Review the flagged values against the label before validation.")
    } else if (shared_code) {
      c("Barcode match", "match", label_check)
    } else if (numeric && x$score >= threshold()) {
      c("Similar profile", "verify", label_check)
    } else if (x$score >= threshold()) {
      c("Possible duplicate", "verify", label_check)
    } else {
      c("Likely new", "neutral", label_check)
    }
    issues <- case_issues()
    div(`data-case-id` = item$id,
      div(class = "case-guide",
        div(class = "case-guide-heading", status_badge(signal[1], signal[2])),
        p(signal[3]),
        if (nrow(issues %||% data.frame())) tags$ul(class = "case-issues",
          lapply(seq_len(nrow(issues)), function(i) tags$li(
            strong(NUTRIENTS[[issues$nutrient[i]]]), "\u2014", issues$issue[i]))),
        if (!numeric) {
          t <- text_flags(); t <- t$issue[t$id == item$id]
          if (length(t)) div(class = "case-text-issues",
            lapply(t, function(k) status_badge(TEXT_ISSUES[[k]], TEXT_ISSUE_TONES[[k]])))
        })
    )
  })
  ranking_pair <- reactive({
    req(input$dataset == "text", !is.null(TEXT_MODEL))
    id <- req(selected_item())
    base <- baseline_similarity()
    model <- learned_scores()
    methods <- list("Name and brand rules" = base, "Learned ranking" = model)
    lapply(methods, function(method) {
      index <- match(id, method$best$id)
      list(id = method$best$best_id[index], score = method$best$best_score[index])
    })
  })
  output$ranking_comparison <- renderUI({
    ranks <- ranking_pair()
    ids <- vapply(ranks, `[[`, "", "id")
    labels <- db()$label[match(ids, db()$id)]
    div(class = "analysis-notes", tags$h3("Ranking comparison"),
      p(class = "hint", "Selected submission:", strong(db()$label[match(selected_item(), db()$id)])),
      p(class = "hint", if (length(unique(ids)) == 1L) "Both methods rank the same candidate first."
      else "The methods rank different candidates first. Check each candidate's product evidence."),
      div(class = "record-pair", lapply(seq_along(ranks), function(i) div(class = "record ranking-card",
        span(class = "record-label", names(ranks)[i]),
        strong(labels[i]), p(class = "hint", "Top score", score_badge(ranks[[i]]$score, threshold())),
        candidate_button(ids[i], selected_item(), selected_candidate())))))
  })
  observeEvent(input$explore_candidate, {
    choice <- input$explore_candidate
    if (!identical(choice$case, selected_item()) || !is.character(choice$id) || length(choice$id) != 1L) return()
    if (input$dataset != "text") return()
    ids <- vapply(ranking_pair(), `[[`, "", "id")
    if (choice$id %in% ids) {
      selected_candidate(choice$id)
      open_pending_case(choice$case)
    }
  })
  output$comparison_details <- renderUI({
    x <- comparison()
    numeric <- input$dataset == "numeric"
    item <- x$pending
    shared_code <- !numeric && x$has_match && x$sim$barcode[item$id, x$candidate]
    stored <- if (!numeric) proposal()
    online <- if (!is.null(stored)) online_fields(stored$values)
    rows <- if (numeric) numeric_comparison(item, x$active) else text_comparison(item, x$active, x$sim, x$candidate, online)
    tagList(
      if (numeric) tags$h4(class = "evidence-title", "Values per 100 g"),
      comparison_body(rows, numeric, online = !is.null(online), item_id = item$id),
      if (!is.null(online)) p(class = "hint", "Empty fields can be filled with what was found online. The score is updated at once.")
    )
  })
  output$score_why <- renderUI({
    x <- comparison()
    numeric <- input$dataset == "numeric"
    item <- x$pending
    shared_code <- !numeric && x$has_match && x$sim$barcode[item$id, x$candidate]
    if (numeric) return(NULL)
    if (x$has_match) {
      name <- x$sim$name[item$id, x$candidate]
      brand <- x$sim$brand[item$id, x$candidate]
      cats <- c(item$cat_list[[1]], x$active$cat_list[[1]])
      same_cat <- if ("Uncategorised" %in% cats) NA else any(item$cat_list[[1]] %in% x$active$cat_list[[1]])
      words <- text_clue_words(name, brand, same_cat)
      if (shared_code) div(class = "whybox", tags$h4(class = "evidence-title", "Why this score?"),
        p(class = "hint", "They share a barcode. That is the strongest clue, so the score is 100%."))
      else if (learned()) {
        b <- coef(TEXT_MODEL$fit)
        parts <- 10 * c(name = b[["name"]] * name,
                        brand = b[["brand"]] * (if (is.na(brand)) name else brand),
                        category = b[["categoryTRUE"]] * isTRUE(same_cat))
        score_points(parts, needed = 10 * (qlogis(threshold()) - b[["(Intercept)"]]), words,
                     max_points = 10 * sum(pmax(0, b[c("name", "brand", "categoryTRUE")])))
      } else {
        parts <- if (is.na(brand)) c(name = 100 * name)
                 else 100 * c(name = TEXT_WEIGHTS[["name"]] * name, brand = TEXT_WEIGHTS[["brand"]] * brand)
        tagList(score_points(parts, needed = 100 * threshold(), words[names(parts)], max_points = 100),
          p(class = "hint", "Category is not used by the name and brand rules."))
      }
    }
  })

  # Q6. Keep score density and calibration information visible alongside the threshold controls.
  histogram_cases <- reactive({
    f <- flagged()
    f <- f[f$comparable, ]
    f$bin <- findInterval(f$best_score, SCORE_BREAKS, rightmost.closed = TRUE)
    f[order(-f$best_score, f$id), ]
  })
  histogram_minimum <- reactive({
    if (identical(input$dataset, "numeric") && threshold() >= .75 &&
        (input$scenario_threshold %||% threshold()) >= .75) .75 else 0
  })
  output$score_hist <- renderD3({
    list(scores = I(histogram_cases()$best_score),
         known = I(if (learned()) numeric() else similarity()$known),
         breaks = I(SCORE_BREAKS), minimum = histogram_minimum(),
         threshold = threshold(), preview = input$scenario_threshold,
         selected = selected_score_bin(), dataset = input$dataset, learned = learned())
  })
  output$lower_score_note <- renderUI({
    if (histogram_minimum() == 0) return(NULL)
    count <- sum(histogram_cases()$best_score < histogram_minimum())
    if (count) actionButton("show_lower_scores", class = "btn-sm lower-scores-button",
      sprintf("+ %d %s below %d%% (not in the chart) → show", count, if (count == 1) "product" else "products",
              round(100 * histogram_minimum())))
  })
  observeEvent(input$show_lower_scores, {
    if (histogram_minimum() > 0) open_filtered_queue(score_bin = if (!identical(selected_score_bin(), 0L)) 0L)
  })
  observeEvent(input$score_hist_bin, {
    choice <- input$score_hist_bin
    if (!identical(choice$dataset, input$dataset) || !identical(choice$learned, learned()) ||
        !isTRUE(choice$bin %in% histogram_cases()$bin)) return()
    bin <- as.integer(choice$bin)
    open_filtered_queue(score_bin = if (!identical(bin, selected_score_bin())) bin)
  })
  observeEvent(learned(), selected_score_bin(NULL), ignoreInit = TRUE)
  threshold_changes <- reactive({
    draft <- req(input$scenario_threshold)
    f <- flagged()
    f <- f[f$comparable, ]
    before <- f$best_score >= threshold()
    after <- f$best_score >= draft
    changed <- f[before != after, ]
    changed$enters <- after[before != after]
    changed$product <- db()$label[match(changed$id, db()$id)]
    list(current = sum(before), preview = sum(after), changed = changed)
  })
  output$threshold_counts <- renderUI({
    result <- threshold_changes()
    tags$dl(class = "threshold-counts", `aria-label` = "Flagged submissions by threshold",
      div(class = "threshold-count current", tags$dt("Flagged now"), tags$dd(result$current)),
      div(class = "threshold-count preview", tags$dt("Flagged in preview"), tags$dd(result$preview)))
  })
  output$threshold_changes <- renderUI({
    changed <- threshold_changes()$changed
    added <- sum(changed$enters)
    if (!nrow(changed)) return(NULL)
    tags$details(class = "dashboard-options",
      tags$summary(sprintf("Inspect %d affected %s", nrow(changed), if (nrow(changed) == 1) "submission" else "submissions")),
      div(class = "scenario-totals", status_badge(sprintf("%d enter the flagged group", added), "verify"),
        status_badge(sprintf("%d leave the flagged group", nrow(changed) - added), "neutral")),
      tags$ul(class = "scenario-cases", lapply(head(seq_len(nrow(changed)), 8), function(i) tags$li(
        tags$button(type = "button", class = "scenario-case", `data-scenario-case` = changed$id[i],
          strong(changed$product[i]),
          span(class = "hint", sprintf("%s at %s", if (changed$enters[i]) "Enters" else "Leaves",
            score_text(changed$best_score[i]))))))),
      if (nrow(changed) > 8) p(class = "hint", sprintf("Showing 8 of %d changed submissions.", nrow(changed))))
  })
  observeEvent(input$scenario_case, {
    id <- input$scenario_case
    if (isTRUE(id %in% threshold_changes()$changed$id)) open_pending_case(id)
  })
  output$threshold_story <- renderUI({
    f <- flagged()
    at <- threshold()
    initial <- method_default()
    count <- function(t) sum(f$comparable & f$best_score >= t, na.rm = TRUE)
    delta <- count(at) - count(initial)
    known <- similarity()$known
    tagList(
      if (delta) p(class = "hint", sprintf("The live threshold flags %d %s than the default of %.2f.",
        abs(delta), if (delta > 0) "more" else "fewer", initial)),
      if (input$dataset == "text" && !learned()) p(class = "hint",
        strong(sprintf("%d of %d", sum(known >= at), length(known))),
        "known barcode pairs also meet this threshold using name and brand alone."),
      if (input$dataset == "numeric") p(class = "hint",
        "Profile similarity describes nutrients. Confirm identity from the label. Products with insufficient overlap are excluded from the histogram.")
    )
  })
  output$rankings_calibration <- renderUI({
    if (!identical(input$dataset, "text")) return(NULL)
    known <- baseline_similarity()$known
    if (length(known)) p(class = "hint",
      strong(sprintf("%d of %d", sum(known >= threshold()), length(known))),
      "known barcode pairs meet this cutoff using product details.")
  })
  # Q6. How sure is the app? Plain lead + cross-validated proof under the histogram.
  output$howsure_lead <- renderUI({
    h <- histogram_cases()
    if (!nrow(h)) return(NULL)
    above <- sum(h$best_score >= threshold())
    p(class = "howsure-lead", strong(sprintf("%d of %d", above, nrow(h))),
      sprintf("comparable submissions reach the threshold of %d%%. Most scores are %s.",
        round(100 * threshold()), if (mean(h$best_score < threshold()) >= .5) "below it, so most products look new" else "above it"))
  })
  output$howsure <- renderUI({
    if (input$dataset == "numeric") return(div(class = "howsure-box",
      tags$h3("Can we trust it?"),
      p("Nutrient profiles have no name or barcode, so there are no known copies to test the score on."),
      p(class = "hint", "Equal numbers are no proof: different foods can share the same values. Always check the label.")))
    cv <- TEXT_MODEL$cv
    if (is.null(cv)) return(NULL)
    is_learned <- learned()
    method <- if (is_learned) "learned" else "baseline"
    other <- if (is_learned) "baseline" else "learned"
    other_th <- if (is_learned) DEFAULT_THRESHOLD[["text"]] else LEARNED_THRESHOLD
    st <- trust_stats(cv, method, threshold(), other, other_th)
    names_m <- c(baseline = "name and brand rules", learned = "learned ranking")
    better <- st$found > st$other_found && st$p < .05
    worse <- st$found < st$other_found && st$p < .05
    div(class = "howsure-box",
      tags$h3("Can we trust it?"),
      div(class = "trust-tiles",
        div(class = "trust-tile", strong(sprintf("%d of %d", st$found, st$n)), span("known copies found"),
            span(class = "hint", sprintf("95%% CI %d–%d%%", round(100 * st$lo), round(100 * st$hi)))),
        div(class = "trust-tile", strong(sprintf("%.1f%%", 100 * st$false_alarm)), span("false alarms"),
            span(class = "hint", sprintf("of %d different products", st$negatives)))),
      p(sprintf("With the %s at %d%%: %d found. The %s at %d%% would find %d (%.1f%% false alarms).",
        names_m[[method]], round(100 * threshold()), st$found, names_m[[other]], round(100 * other_th),
        st$other_found, 100 * st$other_false_alarm)),
      p(class = paste("trust-verdict", if (better) "better" else if (worse) "worse" else "same"),
        if (better) sprintf("Clearly better: %d copies found only by this method, %d only by the other (McNemar %s).", st$only_now, st$only_old, format_p(st$p))
        else if (worse) sprintf("Clearly worse: %d copies found only by the other method, %d only by this one (McNemar %s).", st$only_old, st$only_now, format_p(st$p))
        else sprintf("No clear difference: %d vs %d copies found only by one method (McNemar %s).", st$only_now, st$only_old, format_p(st$p))),
      p(class = "hint", "Tested on products in the database that share a barcode (known copies). Cross-validated, 5 folds."))
  })
  output$model_evaluation <- renderUI({
    if (input$dataset != "text" || is.null(TEXT_MODEL$cv)) return(NULL)
    cv <- TEXT_MODEL$cv
    rows <- list(c("Name and brand rules", "baseline", DEFAULT_THRESHOLD[["text"]]),
                 c("Learned ranking", "learned", LEARNED_THRESHOLD))
    div(class = "analysis-notes",
      tags$h3("Both methods at their default threshold"),
      tags$table(class = "cmp",
        tags$thead(tags$tr(tags$th(scope = "col", "Method"), tags$th(scope = "col", "Threshold"),
          tags$th(scope = "col", "Known found"), tags$th(scope = "col", "False alarms"))),
        tags$tbody(lapply(rows, function(r) {
          th <- as.numeric(r[3]); copy <- cv$duplicate == 1
          tags$tr(tags$th(scope = "row", r[1]), tags$td(sprintf("%.2f", th)),
            tags$td(sprintf("%d of %d", sum(cv[[r[2]]][copy] >= th), sum(copy))),
            tags$td(sprintf("%.1f%%", 100 * mean(cv[[r[2]]][!copy] >= th))))
        }))),
      p(class = "hint", sprintf("Trained on %d pairs. The learned score is a chance between 0 and 1; it rarely goes above 0.6, so it has its own threshold (%.2f).",
        TEXT_MODEL$training_pairs, LEARNED_THRESHOLD)))
  })

  # Q3. The lookup is explicit and proposals are keyed by dataset and product.
  web_values <- eventReactive(input$enrich, {
    req(input$dataset == "text", selected_item())
    item <- comparison()$pending
    lookup_message(NULL)
    result <- tryCatch(withProgress(message = "Looking up nutrition on Open Food Facts", lookup_nutrition(item)),
      error = function(e) {
        message(conditionMessage(e))
        structure(list(), class = "lookup_error")
      })
    list(id = item$id, result = result)
  })
  observeEvent(web_values(), {
    result <- web_values()
    if (inherits(result$result, "lookup_error")) {
      lookup_message(list(id = result$id, text = "Open Food Facts is unavailable. Try again or enter the values from the label."))
    } else if (is.null(result$result)) {
      lookup_message(list(id = result$id, text = "No nutrition was found. You can enter the values from the label."))
    } else {
      write_event(store, "text", result$id, "enrichment", result$result)
      proposal_tick(proposal_tick() + 1L)
    }
  })
  proposal <- reactive({
    proposal_tick()
    req(input$dataset == "text", selected_item())
    latest_proposal(store, "text", selected_item())
  })
  # Q3. Online values sit next to the new product, so nothing has to be compared by scrolling
  output$enrich_table <- renderUI({
    if (input$dataset != "text" || is.null(selected_item())) return(NULL)
    item <- comparison()$pending
    stored <- proposal()
    notice <- lookup_message()
    button <- actionButton("enrich", if (is.null(stored)) "Find nutrition online" else "Search again",
      icon = icon("globe"), class = if (is.null(stored)) "btn-primary btn-sm" else "btn-outline-secondary btn-sm")
    message <- if (!is.null(notice) && identical(notice$id, selected_item())) p(class = "hint", role = "status", notice$text)
    if (is.null(stored)) return(review_area("🌐", "Nutrition online",
      "Look up this product on Open Food Facts.", "online",
      div(class = "online-empty", button, message)))
    source <- stored$values
    by_code <- startsWith(source$how, "barcode")
    values <- source$values[!is.na(source$values)]
    review_area("🌐", "Nutrition found online",
      "Same product? Then use its values.", "online",
      div(class = "online-compare",
        div(class = "online-col", span(class = "record-label", "This new product"),
          strong(item$label), span(class = "hint", display_value(item$brands)),
          span(class = "hint mono", display_value(item$barcode))),
        div(class = "online-match", evidence_mark(if (by_code) "same" else "close",
          if (by_code) "same barcode" else "found by name: check it")),
        div(class = "online-col", span(class = "record-label", "Found online"),
          strong(source$product), span(class = "hint", "found by ", source$how, " · ", substr(stored$date, 1, 10)),
          tags$a("Open the source", href = source$url, target = "_blank", rel = "noopener noreferrer"))),
      div(class = "online-values", lapply(names(values), function(key)
        div(class = "online-value", span(NUTRIENTS[[key]]), strong(nutrient_value(values[[key]], key))))),
      div(class = "online-foot", p(class = "hint", "Per 100 g. “New product” starts with these values."),
        button, message))
  })
  # Fill an empty field of the new product with the value found online (saved as an event)
  observeEvent(input$fill_field, {
    choice <- input$fill_field
    req(input$dataset == "text", identical(choice$item, selected_item()), isTRUE(choice$field %in% FILLABLE))
    stored <- req(proposal())
    value <- online_fields(stored$values)[[choice$field]]
    req(length(value) == 1, !is.na(value), nzchar(value))
    write_event(store, "text", choice$item, "fill", list(field = choice$field, value = value))
    refresh(refresh() + 1L)
    showNotification(sprintf("Filled in: %s", value), type = "message", duration = 3)
  })
  output$review_actions <- renderUI({
    if (is.null(selected_item())) return(NULL)
    x <- comparison()
    text <- input$dataset == "text"
    shared_code <- text && x$has_match && x$sim$barcode[x$pending$id, x$candidate]
    new_path <- text && !shared_code && (!x$has_match || x$score < threshold())
    issue <- strongest_issue()
    # the app's tip: copy when the match reaches the threshold, otherwise new (after fixing values)
    tip <- if (identical(issue, "Impossible")) "new"
      else if (shared_code || (x$has_match && isTRUE(x$score >= threshold()))) "duplicate" else "new"
    choice <- function(id, kind, icon_char, title, what, disabled = FALSE) {
      b <- actionButton(id, class = paste("choice", paste0("choice-", kind), if (tip == kind) "suggested"),
        label = tagList(
          if (tip == kind) span(class = "choice-tip", "★ App's tip"),
          span(class = "choice-icon", `aria-hidden` = "true", icon_char),
          span(class = "choice-title", title), span(class = "choice-what", what)))
      if (disabled) b$attribs$disabled <- "disabled"
      b
    }
    div(class = "decision-area", `data-case-id` = x$pending$id,
      div(class = "decision-head", review_step_title(4, "What do you decide?")),
      div(class = "choice-row",
        choice("review_duplicate", "duplicate", "⇄", "Same product",
          if (!x$has_match) "No match to link to" else if (text) "Link it to the match in the database"
          else "Copy the values of the match", disabled = !x$has_match),
        choice("review_new", "new", "✦", "New product",
          if (identical(issue, "Impossible")) "Correct the values, then validate"
          else if (identical(issue, "Missing")) "Complete the values, then validate"
          else "Validate it as a new product"),
        choice("review_reject", "reject", "✕", "Wrong", "Reject the submission")))
  })

  modal_state <- reactiveVal(NULL)
  numeric_inputs <- function(values = NULL) div(class = "nutrition-form",
    lapply(names(NUTRIENTS), function(key) numericInput(paste0("edit_", key), NUTRIENTS[[key]],
      value = if (is.null(values)) NA_real_ else values[[key]], min = 0)))
  read_numeric <- function() setNames(vapply(names(NUTRIENTS), function(key) {
    value <- input[[paste0("edit_", key)]]
    if (length(value) == 1 && is.finite(value)) value else NA_real_
  }, 0), names(NUTRIENTS))
  save_footer <- function(label) tagList(modalButton("Cancel"), actionButton("save_dialog", label, class = "btn-primary"))
  observeEvent(input$intake, {
    ds <- req(input$dataset)
    modal_state(list(type = "intake", dataset = ds))
    showModal(modalDialog(title = if (ds == "text") "Add a pending text product" else "Add a pending nutrient profile",
      tags$p(if (ds == "text") "Enter the scanned product details. It will enter the text review queue."
             else "Enter values per 100 g. Leave unknown nutrients blank."),
      if (ds == "text") tagList(textInput("edit_name", "Product name"), textInput("edit_brand", "Brand"),
        textInput("edit_barcode", "Barcode"), textInput("edit_remarks", "French or alternative name"))
      else numeric_inputs(),
      textInput("edit_category", "Categories (comma-separated, optional)"), footer = save_footer("Add to review queue")))
  })
  open_decision <- function(type) {
    req(review_open())
    x <- comparison()
    ds <- input$dataset
    stored <- if (ds == "text") proposal() else NULL
    modal_state(list(type = type, dataset = ds, id = x$pending$id, candidate = x$candidate))
    if (type == "duplicate") {
      req(x$has_match)
      title <- if (ds == "text") "Link to an active product" else "Copy the active profile"
      showModal(modalDialog(title = title,
        p("Confirm these products are identical:", strong(x$pending$label), "and", strong(x$active$label)),
        p(if (ds == "text") "The duplicate will point to the active product in the text dataset."
          else "The active product's nutrient values will be recorded for this duplicate."),
        if (ds == "numeric") tags$table(class = "cmp proposal-table",
          tags$thead(tags$tr(tags$th(scope = "col", "Nutrient"), tags$th(scope = "col", "Value per 100 g"))),
          tags$tbody(lapply(names(NUTRIENTS), function(key) tags$tr(
            tags$th(scope = "row", NUTRIENTS[[key]]), tags$td(nutrient_value(x$active[[key]], key)))))),
        footer = save_footer("Confirm duplicate")))
    } else if (type == "new") {
      values <- if (ds == "numeric") numeric_values(x$pending) else stored$values$values
      showModal(modalDialog(title = "Validate a new product", size = "l",
        p("Verify the values per 100 g for", strong(x$pending$label), "before saving."),
        numeric_inputs(values), textInput("edit_source", "Source or verification note",
          value = stored$values$url %||% ""),
        footer = save_footer("Validate product")))
    } else {
      showModal(modalDialog(title = "Reject submission",
        p("Reject", strong(x$pending$label), "and remove it from the review queue."),
        textAreaInput("edit_reason", "Reason for rejection"), footer = save_footer("Confirm rejection")))
    }
  }
  observeEvent(input$review_duplicate, open_decision("duplicate"))
  observeEvent(input$review_new, open_decision("new"))
  observeEvent(input$review_reject, open_decision("reject"))
  observeEvent(input$save_dialog, {
    change <- req(modal_state())
    ds <- change$dataset
    if (change$type == "intake") {
      values <- if (ds == "text") {
        name <- trimws(input$edit_name %||% "")
        barcode <- trimws(input$edit_barcode %||% "")
        if (!nzchar(name) && !length(split_barcodes(barcode)[[1]])) {
          showNotification("Enter a product name or a valid barcode.", type = "error")
          return()
        }
        c(name = if (nzchar(name)) name else paste("Barcode", barcode),
          brands = na_if_blank(input$edit_brand), barcode = na_if_blank(barcode),
          remarks = na_if_blank(input$edit_remarks))
      } else read_numeric()
      if (ds == "numeric" && all(is.na(values))) {
        showNotification("Enter at least one nutrient value.", type = "error")
        return()
      }
      product <- submitted_row(DATA[[ds]], ds, values, na_if_blank(input$edit_category))
      saved <- write_event(store, ds, product$id, "submission", product)
    } else {
      value <- list(outcome = change$type)
      if (change$type == "duplicate") {
        rows <- data_sets()[[ds]]
        active <- rows[rows$id %in% change$candidate & rows$active == 1, ]
        if (nrow(active) != 1L) {
          showNotification("The active candidate is unavailable. Reopen the comparison.", type = "error")
          return()
        }
        value$candidate <- active$id
        if (ds == "numeric") value$values <- numeric_values(active)
        else {
          records <- load_queue_changes(store, ds)
          canonical <- which(records$item == active$id & records$kind == "review")
          if (length(canonical)) value$values <- records$value[[canonical[1]]]$values
        }
      } else if (change$type == "new") {
        value$values <- read_numeric()
        value$source <- na_if_blank(input$edit_source)
      } else {
        value$reason <- na_if_blank(input$edit_reason)
        if (is.na(value$reason)) {
          showNotification("Enter a reason for rejection.", type = "error")
          return()
        }
      }
      if (!is.null(value$values)) {
        problems <- check_nutrition(value$values)
        if (nrow(problems)) {
          keys <- unique(problems$nutrient)
          showNotification(paste("Check these fields:", paste(NUTRIENTS[keys], collapse = ", ")), type = "error", duration = 8)
          return()
        }
      }
      saved <- write_event(store, ds, change$id, "review", value)
    }
    if (!saved) {
      showNotification("This submission has already been saved or reviewed.", type = "warning")
      return()
    }
    if (change$type != "intake" && identical(ds, input$dataset)) {
      ids <- pending_view()$id
      current <- match(change$id, ids)
      remaining <- setdiff(ids, change$id)
      if (identical(input$section, "inbox") && !is.na(current) && length(remaining)) {
        requested_item(remaining[min(current, length(remaining))])
      } else close_case()
    }
    modal_state(NULL)
    removeModal()
    refresh(refresh() + 1L)
    showNotification(if (change$type == "intake") "Product added to the review queue." else "Review decision saved.", type = "message")
    if (change$type == "intake") {
      set_chart_filters()
      requested_item(product$id)
      updateTextInput(session, "queue_search", value = "")
      updateSelectInput(session, "queue_filter", selected = "all")
    }
  })

  # ---- History and "Download my work" -------------------------------------
  history <- reactive({
    refresh()
    queue_events()
    proposal_tick()
    work_history(store, DATA)
  })
  output$history_summary <- renderUI({
    h <- history()
    if (!nrow(h)) return(p(class = "hint", "Nothing has been done yet. Decisions you save will appear here."))
    counts <- table(factor(h$action, levels = unique(c(HISTORY_ACTIONS, h$action))))
    counts <- counts[counts > 0]
    div(class = "history-summary",
      tags$strong(sprintf("%d %s", nrow(h), if (nrow(h) == 1) "action" else "actions")),
      span(paste(sprintf("%s: %d", names(counts), as.integer(counts)), collapse = " · ")))
  })
  output$history_table <- renderDT({
    h <- history()
    h$time <- format(h$time, "%Y-%m-%d %H:%M")
    names(h) <- c("When", "Dataset", "Product", "ID", "Action", "Details")
    datatable(h, rownames = FALSE, selection = "none",
      options = list(pageLength = 15, order = list(list(0, "desc")), language = list(emptyTable = "Nothing has been done yet.")))
  })
  output$download_work <- downloadHandler(
    filename = function() paste0("foodcheck-my-work-", format(Sys.time(), "%Y-%m-%d"), ".csv"),
    content = function(file) {
      h <- history()
      h$time <- format(h$time, "%Y-%m-%d %H:%M:%S")
      utils::write.csv(h, file, row.names = FALSE, fileEncoding = "UTF-8")
    })
}

na_if_blank <- function(value) {
  value <- trimws(value %||% "")
  if (nzchar(value)) value else NA_character_
}

shinyApp(foodcheck_ui(), server)
