# ===========================================================================
# FoodCheck - Team F8
# One dashboard that helps a dietitian check new foods, one by one:
#   is it a food we already have (copy), a new food, or is something wrong?
# Run with:  shiny::runApp()
# ===========================================================================
library(shiny)
library(bslib)

for (f in list.files("R", full.names = TRUE)) source(f, encoding = "UTF-8", local = TRUE)  # same env as DATA/SIM

# ---- data + heavy work, once at start-up (saved in cache/ after the first run)
# The two files are NEVER merged: input$dataset decides which one we work on.
DATA <- list(
  text    = load_text("data/text_food.xlsx"),
  numeric = load_numeric("data/numeric_food.xlsx")
)
message("Getting everything ready (only slow the very first time)…")
MODEL <- cached("match_model", c("data/text_food.xlsx", "R/model.R", "R/clean.R"),
                train_match_model(DATA$text))
SIM <- list(
  text = cached("text_sim", c("data/text_food.xlsx", "R/similarity.R", "R/model.R", "R/clean.R"), {
    s <- text_similarity(DATA$text, MODEL); s$best <- best_matches(s); s
  }),
  numeric = cached("numeric_sim", c("data/numeric_food.xlsx", "R/similarity.R", "R/clean.R"), {
    s <- numeric_similarity(DATA$numeric); s$best <- best_matches(s); s$shared <- NULL; s
  })
)
dimnames(SIM$text$barcode) <- dimnames(SIM$text$score)
# guessed shelves for new foods without one + how well that works (R/shelf_guess.R)
SHELF <- cached("shelf_guess", c("data/text_food.xlsx", "data/numeric_food.xlsx", "R/shelf_guess.R", "R/similarity.R", "R/clean.R"),
                build_shelf_guess(DATA, SIM))
# test copies for "How strict?" in the numeric file (R/tradeoff.R)
NUM_TRADEOFF <- cached("numeric_tradeoff", c("data/numeric_food.xlsx", "R/tradeoff.R", "R/similarity.R", "R/clean.R"),
                       tradeoff_numeric(DATA$numeric))
QUALITY <- quality_issues(DATA$numeric)
WRONG_IDS <- unique(QUALITY$id[QUALITY$severity %in% c("Impossible", "Suspicious")])
DATASET_NAME <- c(text = "Foods with a name", numeric = "Foods with only numbers")
restore_added()        # foods typed in earlier (added_foods.csv)
start_online_fetch()   # looks up new foods online in the background (fetch_online.R)
TEXT_SHELVES <- sort(unique(setdiff(unlist(DATA$text$cat_list[DATA$text$active == 1]), "Uncategorised")))
NUM_SHELVES  <- sort(unique(setdiff(unlist(DATA$numeric$cat_list[DATA$numeric$active == 1]), "Uncategorised")))

# ---------------------------------------------------------------- UI ------
# "?v=<time>" makes the browser fetch a file again after it changed (no stale cache)
asset <- function(f) paste0(f, "?v=", as.integer(file.mtime(file.path("www", f))))
seg <- function(id, choices, selected = NULL) div(class = "seg", radioButtons(id, NULL, choices, selected, inline = TRUE))

ui <- page(
  title = "FoodCheck",
  theme = bs_theme(version = 5, bg = "#f3f5f8", fg = "#1c2433", primary = "#1b6fe8",
                   base_font = font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "sans-serif")),
  tags$head(
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap"),
    tags$link(rel = "icon", href = "data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 100 100'><text y='.9em' font-size='90'>\U0001F957</text></svg>"),
    tags$link(rel = "stylesheet", href = asset("style.css")),
    tags$script(src = asset("d3.min.js")),
    tags$script(src = asset("charts.js")),
    tags$script(src = asset("app.js"))
  ),
  div(class = "topbar",
      div(class = "brand", span(class = "logo", "\U0001F957"),
          div(div(class = "brand-name", "FoodCheck"), div(class = "brand-sub", "Keep the food list clean"))),
      seg("dataset", setNames(names(DATASET_NAME), DATASET_NAME)),
      div(class = "top-right",
          div(class = "strict", span(class = "strict-lab", title = "Strict = only foods that are very alike are called a copy.", "How strict?"),
              seg("strict", c(Easy = "easy", Normal = "normal", Strict = "strict"), "normal")),
          actionButton("add_open", "Add a food", icon = icon("plus"), class = "btn-top btn-add"),
          downloadButton("download", "Download my work", class = "btn-top"))
  ),
  div(class = "wrap",
      uiOutput("summary"),
      div(class = "main-grid",
          div(class = "panel list-panel",
              div(class = "panel-head", h2("Foods to check"),
                  textInput("search", NULL, placeholder = "\U0001F50D  Search a food or brand")),
              uiOutput("chips"),
              div(id = "food_box", class = "food-list", uiOutput("food_list"))),
          div(class = "panel detail-panel", uiOutput("detail"))
      ),
      div(class = "bottom-grid",
          div(class = "panel",
              h2("Which shelves have the most to check?"),
              p(class = "hint", "Tap a shelf to see only its foods. Tap it again to see everything."),
              uiOutput("shelves")),
          div(class = "panel",
              h2("How sure is the app?"),
              uiOutput("howsure_lead"),
              d3Output("score_hist", "hist", "250px"),
              uiOutput("howsure"))
      ),
      div(class = "foot", "FoodCheck · Team F8 · The app gives a tip. You decide.")
  )
)

# ------------------------------------------------------------ server ------
server <- function(input, output, session) {

  ds        <- reactive(input$dataset %||% "text")
  data_ver  <- reactiveVal(0)      # +1 when a food is added
  db        <- reactive({ data_ver(); DATA[[ds()]] })
  sim       <- reactive({ data_ver(); SIM[[ds()]] })
  # online values found by the background job (or by "Look it up"); re-read when the file changes
  online    <- reactivePoll(4000, session,
                            function() if (file.exists(ONLINE_FILE)) file.mtime(ONLINE_FILE) else 0,
                            read_online)
  threshold <- reactive(STRICTNESS[[ds()]][[input$strict %||% "normal"]])
  search    <- debounce(reactive(tolower(trimws(input$search %||% ""))), 250)
  guesses   <- reactive({ data_ver(); shelf_guesses(ds()) })            # guessed shelves (R/shelf_guess.R)
  checks    <- reactive({ data_ver(); if (ds() == "text") text_checks(DATA$text[DATA$text$active == 0, ]) })  # R/barcode.R
  # the shelves of foods: the real ones, plus the app's guess when a food has no shelf yet
  shelves_of <- function(ids) {
    cl <- db()$cat_list[match(ids, db()$id)]
    g <- guesses(); i <- match(ids, g$id)
    add <- ifelse(g$show[i] %in% TRUE, g$guess[i], NA_character_)
    mapply(function(c, a) if (is.na(a)) c else c(c, a), cl, add, SIMPLIFY = FALSE, USE.NAMES = FALSE)
  }

  decisions <- reactiveVal(load_decisions())
  sel_item  <- reactiveVal(NULL)   # the food we are looking at
  sel_match <- reactiveVal(NULL)   # the food from the list we compare it with
  filt      <- reactiveVal("todo")
  shelf     <- reactiveVal(NULL)
  web       <- reactiveVal(NULL)   # online lookup result
  band      <- reactiveVal(NULL)   # bar clicked in the "How sure" chart

  observeEvent(input$dataset, {
    sel_item(NULL); sel_match(NULL); filt("todo"); shelf(NULL); web(NULL); band(NULL)
    updateTextInput(session, "search", value = "")
  }, ignoreInit = TRUE)

  # ---- one row per food to check: what the app thinks + what you decided
  foods <- reactive({
    d <- db(); b <- sim()$best; th <- threshold()
    st <- ifelse(!b$comparable, "info", ifelse(b$best_score >= th, "copy", "new"))
    if (ds() == "numeric") st[b$id %in% WRONG_IDS] <- "wrong"
    dec <- decisions(); dec <- dec[dec$dataset == ds(), ]
    f <- data.frame(id = b$id, status = st, score = b$best_score, best_id = b$best_id,
                    barcode = b$barcode_match, decision = dec$decision[match(b$id, dec$id)],
                    stringsAsFactors = FALSE)
    f$title <- food_title(d, f$id, ds())
    f$sub <- food_sub(d, f$id, ds())
    f$best_title <- ifelse(is.na(f$best_id), NA, food_title(d, f$best_id, ds()))
    f$web <- ds() == "text" & f$id %in% online_found(online())
    added <- load_added(); f$added <- f$id %in% (if (is.null(added)) character(0) else added$id)
    ck <- checks()
    f$warn <- if (is.null(ck) || !nrow(ck)) NA_character_
              else ifelse(f$id %in% ck$id[ck$kind == "test"], "test entry?",
                   ifelse(f$id %in% ck$id, "barcode?", NA_character_))
    rank <- c(wrong = 1, copy = 2, new = 3, info = 4)[f$status]
    f[order(rank, -ifelse(is.na(f$score), 0, f$score)), ]
  })

  visible <- reactive({
    f <- foods(); k <- filt()
    f <- if (k == "done") f[!is.na(f$decision), ]
         else if (k == "todo") f[is.na(f$decision), ]
         else f[is.na(f$decision) & f$status == k, ]
    if (!is.null(shelf())) {
      cl <- shelves_of(f$id)      # a guessed shelf counts too (striped in the shelf bars)
      f <- f[vapply(cl, function(c) shelf() %in% c, logical(1)), ]
    }
    if (!is.null(bd <- band())) {
      ok <- f$status != "info" & !is.na(f$score)
      f <- f[ok & (isTRUE(bd$first) | f$score >= bd$x0) & (isTRUE(bd$last) | f$score < bd$x1), ]
    }
    q <- search()
    if (nzchar(q)) f <- f[grepl(q, tolower(paste(f$title, f$sub, f$best_title)), fixed = TRUE), ]
    f
  })

  # ---- selecting a food -------------------------------------------------
  pick <- function(id) {
    if (is.null(id) || is.na(id)) { sel_item(NULL); sel_match(NULL); return(invisible()) }
    f <- isolate(foods())
    sel_item(id)
    sel_match(f$best_id[f$id == id])   # always start from the best match
    web(NULL)
    session$sendCustomMessage("fc-select", id)
  }
  observeEvent(input$pick, pick(input$pick))
  observeEvent(input$pick_match, sel_match(input$pick_match))
  observe({   # there is always a food on screen, and it is one from the (filtered) list
    f <- foods(); v <- visible(); s <- sel_item()
    if (is.null(s) || !(s %in% f$id) || (nrow(v) && !(s %in% v$id))) pick(if (nrow(v)) v$id[1] else NULL)
  })

  # ---- filters ----------------------------------------------------------
  observeEvent(input$filter, filt(if (identical(input$filter, filt())) "todo" else input$filter))
  observeEvent(input$shelf, shelf(if (identical(input$shelf, shelf())) NULL else input$shelf))
  observeEvent(input$clear_shelf, shelf(NULL))
  # the histogram is also a filter: tap a bar to see its foods, tap it again to see all
  observeEvent(input$score_hist_click, {
    v <- input$score_hist_click
    band(if (!is.null(band()) && abs(band()$x0 - v$x0) < 1e-9) NULL else v)
  })
  observeEvent(input$clear_band, band(NULL))

  # ---- decisions (saved to decisions.csv) -------------------------------
  set_decision <- function(id, what) {
    d <- decisions(); d <- d[!(d$dataset == ds() & d$id == id), ]
    if (!is.null(what)) {
      m <- if (what == "copy") (sel_match() %||% NA_character_) else NA_character_
      d <- rbind(d, data.frame(dataset = ds(), id = id, decision = what, match_id = m,
                               time = format(Sys.time(), "%Y-%m-%d %H:%M"), stringsAsFactors = FALSE))
    }
    decisions(d); save_decisions(d)
  }
  observeEvent(input$decide, {
    id <- sel_item(); req(id, input$decide %in% names(DECISION))
    f <- foods(); v <- visible()$id; todo <- f$id[is.na(f$decision)]
    pos <- match(id, v)
    after <- if (!is.na(pos) && pos < length(v)) v[(pos + 1):length(v)] else character(0)
    nxt <- setdiff(intersect(c(after, v), todo), id)[1]
    set_decision(id, input$decide)
    showNotification(paste0("✓ ", f$title[f$id == id], ": ", DECISION[[input$decide]]), duration = 3, type = "message")
    if (!is.na(nxt)) pick(nxt)
  })
  observeEvent(input$undo, { id <- input$undo %||% sel_item(); req(id); set_decision(id, NULL) })

  # ---- online lookup (text file only) -----------------------------------
  observeEvent(input$lookup, {
    id <- sel_item(); req(ds() == "text", id)
    item <- db()[db()$id == id, ]
    res <- withProgress(message = "Looking for this food online…",
                        tryCatch(lookup_nutrition(item), error = function(e) list(error = conditionMessage(e))))
    if (is.null(res$error)) save_online(id, res)   # remember it for next time
    web(list(id = id, res = res))
  })

  # ---- a new food comes in (typed in, or scanned in the real app) --------
  observeEvent(input$add_open, {
    text <- ds() == "text"
    num <- function(id, lab) numericInput(id, lab, NA, min = 0, step = 0.1)
    showModal(modalDialog(
      title = if (text) "Add a new food" else "Add a new food (numbers only)",
      p(class = "hint", "The app checks it right away against all approved foods, and puts it in your list.",
        if (text) " It also looks for its nutrition values online."),
      if (text) tagList(
        textInput("new_name", "Name *", placeholder = "e.g. Rice paper"),
        div(class = "form-2", textInput("new_brand", "Brand", placeholder = "e.g. So Thai"),
            textInput("new_barcode", "Barcode", placeholder = "e.g. 8715017720682")),
        div(class = "form-2", selectizeInput("new_shelf", "Shelf", c("I don't know" = "", setNames(TEXT_SHELVES, cap(TEXT_SHELVES)))),
            textInput("new_french", "French name", placeholder = "optional")))
      else tagList(
        p(class = "hint", "Per 100 g. Fill in at least 5 numbers."),
        div(class = "form-4", num("new_energy", "Energy (kcal)"), num("new_protein", "Protein (g)"),
            num("new_fat", "Fat (g)"), num("new_satfat", "Saturated fat (g)"),
            num("new_carbs", "Carbs (g)"), num("new_sugar", "Sugar (g)"),
            num("new_fibre", "Fibre (g)"), num("new_salt", "Salt (g)")),
        selectizeInput("new_shelf", "Shelf", c("I don't know" = "", setNames(NUM_SHELVES, cap(NUM_SHELVES))))),
      uiOutput("add_error"),
      footer = tagList(modalButton("Cancel"), actionButton("add_go", "Check this food", class = "btn-primary")),
      easyClose = TRUE))
  })
  add_error <- reactiveVal(NULL)
  output$add_error <- renderUI(if (!is.null(add_error())) p(class = "why bad", add_error()))
  observeEvent(input$add_open, add_error(NULL))
  observeEvent(input$add_go, {
    d <- ds()
    vals <- if (d == "text") list(name = input$new_name, brands = input$new_brand, barcode = input$new_barcode,
                                  categories = input$new_shelf, remarks = input$new_french)
            else list(energy = input$new_energy, protein = input$new_protein, fat = input$new_fat,
                      saturated_fatty_acid = input$new_satfat, carbohydrates = input$new_carbs, sugar = input$new_sugar,
                      dietary_fiber = input$new_fibre, salt = input$new_salt, categories = input$new_shelf)
    vals <- lapply(vals, function(v) if (is.null(v) || length(v) == 0) NA else v)
    if (d == "text" && (is.na(vals$name) || !nzchar(trimws(vals$name)))) return(add_error("Please type a name."))
    if (d == "numeric" && sum(!is.na(unlist(vals[NUM_FIELDS[NUM_FIELDS != "categories"]]))) < 1)
      return(add_error("Please fill in some numbers."))
    id <- next_id(DATA[[d]], d)
    row <- make_row(DATA[[d]], d, id, vals)
    add_rows(d, row); save_added(d, id, vals)
    data_ver(data_ver() + 1)
    removeModal()
    filt("todo"); shelf(NULL); band(NULL); updateTextInput(session, "search", value = "")
    pick(id)
    if (d == "text") {   # look it up online at once, like the background job does
      res <- withProgress(message = "Looking for this food online…",
                          tryCatch(lookup_nutrition(DATA$text[DATA$text$id == id, ]), error = function(e) list(error = conditionMessage(e))))
      if (is.null(res$error)) save_online(id, res)
      web(list(id = id, res = res))
    }
    f <- foods()
    showNotification(paste0("✓ Added. The app says: ", STATUS[[f$status[f$id == id]]]$label), duration = 5, type = "message")
  })

  # ---- welcome back: what the app found online since last time ----------
  observeEvent(TRUE, once = TRUE, {
    req(ds() == "text")
    # same count as the line in the top card: new foods still to check (copies take the values of their match)
    f <- foods(); todo_new <- f$id[f$status == "new" & is.na(f$decision)]
    n <- sum(todo_new %in% online_found(online()))
    if (n > 0) showNotification(sprintf("\U0001F310 Welcome back! The app found nutrition values online for %d of the %d new foods. Look for the \U0001F310 sign in the list.",
                                        n, length(todo_new)), duration = 8, type = "message")
  })

  # ---- top card: progress ring + tiles ----------------------------------
  output$summary <- renderUI({
    f <- foods(); total <- nrow(f); done <- sum(!is.na(f$decision)); todo <- f[is.na(f$decision), ]
    keys <- if (ds() == "text") c("copy", "new") else c("copy", "new", "wrong", "info")
    tiles <- lapply(keys, function(k) {
      n <- sum(todo$status == k)
      tags$button(class = paste0("tile t-", k, if (filt() == k) " on" else ""),
                  `data-input` = "filter", `data-value` = k,
                  title = paste("Show only:", STATUS[[k]]$tile),
                  div(class = "tile-top", span(class = "tile-ico", STATUS[[k]]$icon), span(class = "tile-num", n)),
                  div(class = "tile-lab", STATUS[[k]]$tile),
                  div(class = "tile-bar", span(style = sprintf("width:%.0f%%", 100 * n / max(1, nrow(todo))))))
    })
    web_line <- if (ds() == "text") {
      todo_new <- todo$id[todo$status == "new"]; got <- sum(todo_new %in% online_found(online()))
      busy <- fetch_running()
      p(class = "hint web-line", sprintf("\U0001F310 Values found online for %d of the %d new foods%s", got, length(todo_new),
                                         if (busy) " · still looking…" else "."))
    }
    msg <- if (done == 0) "Tap a food in the list to start."
           else if (done == total) "\U0001F389 All done! Great job."
           else sprintf("Nice work! %d done, keep going.", done)
    div(class = "panel summary",
        div(class = "sum-left",
            HTML(ring_svg(done, total)),
            div(class = "sum-eq",
                h2(DATASET_NAME[[ds()]]),
                div(class = "eq",
                    div(class = "eq-cell", div(class = "eq-num", total), div(class = "eq-lab", "To check")),
                    div(class = "eq-op", "−"),
                    div(class = "eq-cell", div(class = "eq-num ok", done), div(class = "eq-lab", "Done")),
                    div(class = "eq-op", "="),
                    div(class = "eq-cell", div(class = "eq-num big", total - done), div(class = "eq-lab", "Left"))),
                p(class = "hint", msg), web_line)),
        div(class = paste0("tiles n", length(keys)), tiles))
  })

  # ---- list -------------------------------------------------------------
  output$chips <- renderUI({
    f <- foods(); todo <- f[is.na(f$decision), ]
    keys <- c("todo", if (ds() == "text") c("copy", "new") else c("copy", "new", "wrong", "info"), "done")
    lab <- c(todo = "To do", copy = "Copies?", new = "New", wrong = "Wrong", info = "No info", done = "Done")
    n <- c(todo = nrow(todo), sapply(setdiff(keys, c("todo", "done")), function(k) sum(todo$status == k)),
           done = sum(!is.na(f$decision)))
    div(class = "chips",
        lapply(keys, function(k) tags$button(class = paste0("chip c-", k, if (filt() == k) " on" else ""),
                                             `data-input` = "filter", `data-value` = k,
                                             lab[[k]], span(class = "chip-n", n[[k]]))),
        if (!is.null(shelf())) tags$button(class = "chip shelf-chip on", `data-input` = "clear_shelf", `data-value` = "x",
                                           "\U0001F5C2 ", if (shelf() == "Uncategorised") "No shelf" else cap(shelf()), " ×"),
        if (!is.null(bd <- band())) tags$button(class = "chip shelf-chip on", `data-input` = "clear_band", `data-value` = "x",
                                                "\U0001F4CA ", if (ds() == "text") "Chance " else "Alike ",
                                                if (isTRUE(bd$first) && ds() == "numeric") sprintf("under %d%%", round(100 * bd$x1))
                                                else sprintf("%d–%d%%", round(100 * bd$x0), round(100 * bd$x1)), " ×"))
  })

  output$food_list <- renderUI({
    v <- visible()
    if (!nrow(v)) return(div(class = "empty", if (filt() == "done") "Nothing done yet." else "\U0001F389 Nothing left here!"))
    text <- ds() == "text"
    right <- ifelse(!is.na(v$decision), '<span class="r-done">✓</span>',
             ifelse(v$status == "wrong", '<span class="r-ico">⚠️</span>',
             ifelse(v$status == "info", '<span class="r-ico">?</span>',
                    sprintf('<span class="r-pct">%s</span><span class="r-cap">%s</span>', pct(v$score),
                            ifelse(v$barcode, "same barcode", if (text) "chance same" else "alike")))))
    line2 <- ifelse(!is.na(v$decision), paste0('<span class="t-dec">', DECISION[v$decision], "</span>"),
                    paste0(esc(v$sub), ' · <span class="t-st">', vapply(v$status, function(s) STATUS[[s]]$label, ""), "</span>"))
    line2 <- paste0(line2, ifelse(v$web, ' <span class="t-web" title="Nutrition values found online">\U0001F310 values found</span>', ""),
                    ifelse(v$added, ' <span class="t-added" title="You added this food">added by you</span>', ""),
                    ifelse(is.na(v$warn), "", paste0(' <span class="t-warn" title="Check the details of this food">⚠️ ', v$warn, "</span>")))
    HTML(paste0(sprintf(
      '<div class="fc-row s-%s%s" data-id="%s" role="button" tabindex="0"><span class="dot"></span><div class="txt"><div class="t1">%s</div><div class="t2">%s</div></div><div class="right">%s</div></div>',
      v$status, ifelse(is.na(v$decision), "", " done"), v$id, esc(v$title), line2, right), collapse = ""))
  })

  # ---- the food on screen ----------------------------------------------
  like_word <- function(s, barcode, text) {
    if (isTRUE(barcode)) return("Same barcode: this is surely the same food")
    if (is.na(s)) return("")
    if (text) { if (s >= .8) "Very likely the same food" else if (s >= .5) "Probably the same food"
                else if (s >= .2) "Maybe the same food" else "Probably a different food" }
    else { if (s >= .98) "Almost exactly the same numbers" else if (s >= .95) "Very close numbers"
           else if (s >= .85) "Numbers a bit alike" else "Different numbers" }
  }
  mark <- function(s) {
    if (is.na(s)) return('<td class="m none"><span class="mi">?</span>Unknown</td>')
    if (s >= .9) '<td class="m same"><span class="mi">✓</span>Same</td>'
    else if (s >= .6) '<td class="m close"><span class="mi">≈</span>Almost</td>'
    else '<td class="m diff"><span class="mi">✗</span>Different</td>'
  }
  macro_bar <- function(r) {
    k <- c(Carbs = 4 * r$carbohydrates, Fat = 9 * r$fat, Protein = 4 * r$protein)
    if (any(is.na(k)) || sum(k) <= 0) return('<span class="hint">not enough numbers</span>')
    p <- 100 * k / sum(k)
    sprintf('<div class="macro"><span class="mc c" style="width:%.1f%%"></span><span class="mc f" style="width:%.1f%%"></span><span class="mc p" style="width:%.1f%%"></span></div><div class="macro-lab"><i class="c"></i>Carbs %.0f%% <i class="f"></i>Fat %.0f%% <i class="p"></i>Protein %.0f%%</div>',
            p[1], p[2], p[3], p[1], p[2], p[3])
  }

  output$detail <- renderUI({
    id <- sel_item()
    if (is.null(id)) return(div(class = "empty big", "\U0001F448 Pick a food from the list."))
    text <- ds() == "text"; th <- threshold()
    f <- foods(); me <- f[f$id == id, ]; d <- db(); P <- d[d$id == id, ]
    mid <- sel_match()
    C <- if (!is.null(mid) && length(mid) && !is.na(mid)) d[d$id == mid, ] else NULL
    sc <- if (!is.null(C)) sim()$score[id, mid] else NA
    bc <- text && !is.null(C) && isTRUE(sim()$barcode[id, mid])
    e <- function(v) ifelse(is.na(v) | v == "", '<span class="hint">—</span>', esc(v))
    n_like <- if (me$status == "info") 0 else sum(sim()$score[id, ] >= th, na.rm = TRUE)

    head <- div(class = "d-head",
                span(class = paste0("badge-st s-", me$status), STATUS[[me$status]]$icon, " ", STATUS[[me$status]]$label),
                h1(me$title), div(class = "d-sub", me$sub))

    decided <- if (!is.na(me$decision)) {
      dd <- decisions(); dd <- dd[dd$dataset == ds() & dd$id == id, ]
      div(class = "decided", span("✅ You said: ", strong(DECISION[[me$decision]])),
          span(class = "hint", dd$time), tags$a(href = "#", class = "undo", `data-input` = "undo", `data-value` = id, "Undo"))
    }

    # the app's tip, in one big coloured box
    issues <- QUALITY[QUALITY$id == id, ]
    tip <- switch(me$status,
      wrong = div(class = "verdict v-wrong", h3("Some numbers can't be right"),
                  tags$ul(lapply(issues$issue[issues$severity != "Missing"], tags$li)),
                  p(class = "tipline", "\U0001F4A1 Tip: remove it, or fix the numbers from the package.")),
      info = div(class = "verdict v-info", h3("We don't know enough about this food"),
                 p(sprintf("Fewer than %d of its 8 numbers are filled in, so we can't compare it with other foods.", MIN_SHARED)),
                 p(class = "tipline", "\U0001F4A1 Tip: look at the package and fill in the numbers, or remove it.")),
      {
        meter <- if (!is.na(sc)) div(class = "meter",
          div(class = "meter-top", span(class = "meter-num", if (bc) "100%" else pct(sc)),
              span(class = "meter-word", like_word(sc, bc, text))),
          div(class = paste0("meter-bar ", if (sc >= th) "hi" else "lo"),
              span(style = sprintf("width:%.0f%%", 100 * sc)),
              tags$i(class = "meter-line", style = sprintf("left:%.0f%%", 100 * th), title = "From here on the app calls it a copy")),
          div(class = "meter-cap", if (text) "Chance that it is the same food" else "How alike the numbers are",
              span(class = "hint", " · the line = where the app starts calling it a copy"))
        )
        if (me$status == "copy")
          div(class = "verdict v-copy",
              h3(if (text) "This food is probably already in the list" else "A food with the same numbers is already in the list"),
              p("It looks like ", strong(me$best_title),
                if (n_like > 1) sprintf(" (and %d more food%s above the line)", n_like - 1, if (n_like > 2) "s" else ""), "."),
              meter,
              if (!text) p(class = "tipline", "\U0001F4A1 Careful: two different foods can have the same numbers. Check the package."))
        else
          div(class = "verdict v-new", h3("This looks like a new food"),
              p("Nothing in the list looks the same. The closest is ", strong(me$best_title), "."),
              meter)
      })

    # does the barcode look real? (text file, R/barcode.R)
    ck <- if (text) { k <- checks(); k[k$id == id, , drop = FALSE] }
    is_test <- !is.null(ck) && any(ck$kind == "test")
    check_box <- if (!is.null(ck) && nrow(ck))
      div(class = "checks", h3("Check the details"),
          lapply(seq_len(nrow(ck)), function(i)
            p(class = paste("why", if (ck$level[i] == "bad") "bad"), if (ck$level[i] == "bad") "⚠️ " else "\U0001F50E ", ck$text[i])),
          p(class = "hint tipline", if (is_test) "\U0001F4A1 Tip: remove it." else "\U0001F4A1 Tip: check the barcode on the package before you decide."))

    # the app's guess for its shelf, when it has none (R/shelf_guess.R)
    guess_cell <- function(cell) {
      g <- guesses(); i <- match(id, g$id)
      if (is.na(i)) return(cell)
      if (is.na(g$guess[i])) return(paste0(cell, '<div class="guess none">The app can\'t guess its shelf: there is not enough to compare it with.</div>'))
      if (!g$show[i]) return(paste0(cell, '<div class="guess none">The app can\'t guess its shelf: its look-alikes are on different shelves.</div>'))
      paste0(cell, sprintf('<div class="guess">\U0001F5C2 App\'s guess: <b>%s</b><span class="hint"> · %d of its %d closest look-alikes (by %s)</span></div>',
                           esc(cap(g$guess[i])), g$n_same[i], GUESS_K, if (text) "name" else "numbers"))
    }

    # the three big buttons
    sugg <- if (is_test) "wrong" else me$status
    btn <- function(k, ico, big, small, disabled = FALSE) {
      b <- tags$button(class = paste0("act a-", k, if (sugg == k) " suggested" else "", if (identical(me$decision, k)) " chosen" else ""),
                       `data-input` = "decide", `data-value` = k,
                       if (sugg == k) span(class = "act-tip", "⭐ App's tip"),
                       span(class = "act-ico", ico), span(class = "act-big", big), span(class = "act-small", small))
      if (disabled) b$attribs$disabled <- "disabled"
      b
    }
    actions <- div(class = "actions",
      h3("What do you say?"),
      div(class = "act-row",
          btn("copy", "\U0001F501", "Same food", if (is.null(C)) "No match to copy from" else "Copy the values of the match", is.null(C)),
          btn("new", "✨", "New food", "Add it to the list"),
          btn("wrong", "\U0001F5D1️", "Wrong", "Remove it")))

    # why: the model is a sum of points per clue (glassbox), text file only
    why_pts <- if (text && !is.null(C) && me$status != "info") {
      if (bc) div(class = "whybox", h3("Why does the app think this?"),
                  p(class = "why", "\U0001F3F7 They have the same barcode. That is the strongest clue: the app is sure it is the same food."))
      else {
        m <- match_points(MODEL, P, C); need <- points_needed(MODEL, th); tot <- sum(m$points)
        # whole points that never contradict the verdict (e.g. never "74 of 74 -> looks new")
        need_r <- ceiling(need)
        tot_r <- if (tot >= need) max(round(tot), need_r) else min(round(tot), need_r - 1)
        scale <- 100 / max(100, m$max)
        cl <- m$clue
        words <- c(
          name  = if (cl[["name"]] >= .8) "The names look a lot alike" else if (cl[["name"]] >= .5) "The names look a bit alike" else "The names don't look alike",
          brand = if (is.na(cl[["brand"]])) "One brand is missing, so we can't check it" else if (cl[["brand"]] >= .9) "Same brand" else if (cl[["brand"]] >= .7) "The brands look a bit alike" else "Different brand",
          shelf = if (is.na(cl[["shelf"]])) "One food has no shelf yet" else if (cl[["shelf"]] == 1) "Same shelf" else "Different shelf")
        ico <- c(name = "\U0001F524", brand = "\U0001F3F7", shelf = "\U0001F5C2")
        segs <- paste0(sprintf('<span class="pts-seg p-%s" style="width:%.1f%%" title="%s: %d points"></span>',
                               names(m$points), scale * pmax(0, m$points), names(m$points), round(m$points)), collapse = "")
        div(class = "whybox", h3("Why does the app think this?"),
            p(class = "hint", sprintf("The app gives points for every clue. With %d points or more, it calls the food a copy.", need_r)),
            HTML(sprintf('<div class="pts-bar">%s<i class="pts-goal" style="left:%.1f%%" title="Needed to be a copy"></i></div>', segs, scale * need)),
            tags$ul(class = "pts-list", lapply(names(m$points), function(k)
              tags$li(span(class = paste0("pts-dot p-", k)), span(class = "pts-ico", ico[[k]]), span(class = "pts-word", words[[k]]),
                      span(class = "pts-n", sprintf("+%d", round(m$points[[k]])))))),
            div(class = paste("pts-total", if (tot >= need) "hi" else "lo"),
                sprintf("Total %d points · needed %d → ", tot_r, need_r),
                strong(if (tot >= need) "could be a copy" else "looks new")))
      }
    }

    # side by side
    compare <- if (!is.null(C) || !text) {
      if (text) {
        s <- function(a, b, m = "cosine") if (is.na(a) || is.na(b)) NA else stringdist::stringsim(a, b, method = m, q = 3)
        name_s <- max(s(P$name_norm, C$name_norm), s(P$name_norm, C$remarks_norm), na.rm = TRUE)
        code_same <- if (!length(P$barcode_list[[1]]) || !length(C$barcode_list[[1]])) NA else as.numeric(any(P$barcode_list[[1]] %in% C$barcode_list[[1]]))
        cat_same <- if (any(c(P$cat_list[[1]], C$cat_list[[1]]) == "Uncategorised")) NA else as.numeric(any(P$cat_list[[1]] %in% C$cat_list[[1]]))
        brand_s <- if (is.na(P$brand_norm) || is.na(C$brand_norm)) NA else stringdist::stringsim(P$brand_norm, C$brand_norm, method = "jw", p = 0.1)
        rows <- list(
          c("Name", e(P$name), e(C$name), mark(name_s)),
          c("French name", e(P$remarks), e(C$remarks), mark(s(P$remarks_norm, C$remarks_norm))),
          c("Brand", e(P$brands), e(C$brands), mark(brand_s)),
          c("Barcode", e(P$barcode), e(C$barcode), mark(code_same)),
          c("Shelf", guess_cell(e(cap(P$categories))), e(cap(C$categories)), mark(cat_same)))
        why <- NULL   # the "Why does the app think this?" points box explains it
      } else {
        fields <- c("energy", "protein", "fat", "saturated_fatty_acid", "carbohydrates", "sugar", "dietary_fiber", "salt_filled")
        close_n <- 0; both_n <- 0
        rows <- lapply(fields, function(fl) {
          a <- P[[fl]]; b <- if (is.null(C)) NA else C[[fl]]
          cl <- if (is.na(a) || is.na(b)) NA else { dl <- abs(a - b); if (dl <= max(.5, .05 * max(a, b))) 1 else if (dl <= max(2, .2 * max(a, b))) .7 else 0 }
          if (!is.na(cl)) { both_n <<- both_n + 1; if (cl >= .7) close_n <<- close_n + 1 }
          lab <- if (fl == "salt_filled") "Salt (g)" else if (fl == "energy") "Energy (kcal)" else paste(NUTRIENTS[[fl]], "(g)")
          c(lab, fmt(a), fmt(b), mark(cl))
        })
        rows <- c(list(c("Shelf", guess_cell(e(cap(P$categories))), if (is.null(C)) "" else e(cap(C$categories)), "<td></td>"),
                       c("Calories from", macro_bar(P), if (is.null(C)) "" else macro_bar(C), "<td></td>")), rows)
        why <- if (is.null(C)) NULL else sprintf("%d of the %d numbers they both have are (almost) the same.", close_n, both_n)
      }
      row_html <- if (is.null(C)) function(r) sprintf("<tr><th>%s</th><td>%s</td></tr>", r[1], r[2])
                  else function(r) sprintf("<tr><th>%s</th><td>%s</td><td>%s</td>%s</tr>", r[1], r[2], r[3], r[4])
      body <- paste0(vapply(rows, row_html, ""), collapse = "")
      div(class = "compare",
          h3(if (is.null(C)) "What we know about it" else "Side by side"),
          if (!is.null(why)) p(class = "why", "\U0001F50E ", why),
          HTML(sprintf('<div class="tbl-wrap"><table class="cmp"><thead><tr><th></th><th>This new food</th>%s</tr></thead><tbody>%s</tbody></table></div>',
                       if (is.null(C)) "" else "<th>Already in the list</th><th></th>", body)))
    }

    # other look-alikes
    others <- if (me$status != "info") {
      row <- sim()$score[id, ]; o <- order(-row)[1:5]
      div(class = "others", h3("Other foods that look alike"),
          p(class = "hint", if (n_like == 0) "No food in the list is above the line." else
                              sprintf("%d food%s in the list %s above the line (could be the same). ", n_like, if (n_like > 1) "s" else "", if (n_like > 1) "are" else "is"),
            "Tap one to compare it instead."),
          div(class = "other-row", lapply(o, function(j) {
            oid <- names(row)[j]
            tags$button(class = paste0("other", if (identical(oid, mid)) " on" else ""),
                        `data-input` = "pick_match", `data-value` = oid,
                        span(class = "o-name", food_title(d, oid, ds())),
                        span(class = "o-sub", food_sub(d, oid, ds())),
                        span(class = "o-pct", pct(row[j])))
          })))
    }

    # online values (text only)
    online <- if (text) {
      w <- web(); saved <- online()[[id]]
      res <- if (!is.null(w) && identical(w$id, id)) w$res else if (!is.null(saved)) saved$res else "none"
      body <- if (identical(res, "none")) NULL
        else if (is.null(res)) p(class = "why", "\U0001F937 We found nothing online for this food. Type the values from the package.")
        else if (!is.null(res$error)) p(class = "why bad", "We could not reach the website. Is the internet on?")
        else {
          v <- res$values; kcal <- v$value[v$nutrient == NUTRIENTS[["energy"]]]
          v <- v[v$nutrient != NUTRIENTS[["energy"]] & !is.na(v$value), ]
          unit <- ifelse(grepl("mg", v$nutrient), "", " g")
          div(class = "facts",
              div(class = "facts-head", div(div(class = "facts-name", res$product),
                                            div(class = "hint", "Found by ", res$how, if (!is.null(saved)) paste0(" on ", saved$time), " · ",
                                                tags$a(href = res$url, target = "_blank", "see the source ↗"))),
                  div(class = "facts-kcal", span(fmt(kcal, 0)), "kcal")),
              HTML(macro_bar(list(carbohydrates = v$value[v$nutrient == NUTRIENTS[["carbohydrates"]]][1],
                                  fat = v$value[v$nutrient == NUTRIENTS[["fat"]]][1],
                                  protein = v$value[v$nutrient == NUTRIENTS[["protein"]]][1]))),
              HTML(paste0('<table class="cmp facts-tbl">', paste0(sprintf("<tr><th>%s</th><td>%s%s</td></tr>", v$nutrient, fmt(v$value), unit), collapse = ""), "</table>")),
              p(class = "hint", "Per 100 g. These numbers are a proposal: check them before you use them."))
        }
      div(class = "online", h3("Find its nutrition values online"),
          p(class = "hint", "We look on Open Food Facts: first with the barcode, then with the name and brand."),
          if (!is.null(saved$res) && identical(res, saved$res)) p(class = "why ok", "\U0001F310 The app already looked this up for you. Here is what it found:"),
          tags$button(class = "btn-soft", `data-input` = "lookup", `data-value` = id,
                      if (is.null(saved)) "\U0001F50E Look it up" else "\U0001F504 Look it up again"),
          body)
    } else if (me$status == "new")
      p(class = "hint online", "Foods with only numbers have no name or barcode, so we can't look them up online.")

    tagList(head, decided, tip, check_box, actions, why_pts, compare, others, online)
  })

  # ---- shelves ----------------------------------------------------------
  output$shelves <- renderUI({
    f <- foods(); todo <- f[is.na(f$decision), ]; d <- db()
    cl <- d$cat_list[match(todo$id, d$id)]
    if (!length(cl)) return(p(class = "hint", "Nothing left to check."))
    real <- unlist(cl); real <- real[real != "Uncategorised"]
    g <- guesses(); i <- match(todo$id, g$id)
    guessed <- g$guess[i][g$show[i] %in% TRUE]                  # foods without a shelf, guessed by the app
    unc <- sum(vapply(cl, function(c) "Uncategorised" %in% c, logical(1)))
    keys <- union(names(table(real)), names(table(guessed)))
    n_real  <- vapply(keys, function(k) sum(real == k), 0L)
    n_guess <- vapply(keys, function(k) sum(guessed == k), 0L)
    top <- head(order(-(n_real + n_guess)), 8)
    mx <- max(c(n_real + n_guess, 1))
    tst <- SHELF$test[[ds()]]
    tagList(
      if (length(guessed)) div(class = "shelf-key",
                               span(class = "sk sk-real"), "shelf in the data",
                               span(class = "sk sk-guess"), "shelf guessed by the app"),
      if (length(top)) div(class = "shelves", lapply(top, function(j) {
        k <- keys[j]
        tags$button(class = paste0("shelf", if (identical(shelf(), k)) " on" else ""),
                    `data-input` = "shelf", `data-value` = k,
                    title = if (n_guess[j]) sprintf("%d with this shelf + %d guessed by the app", n_real[j], n_guess[j]),
                    span(class = "shelf-name", cap(k)),
                    span(class = "shelf-bar",
                         if (n_real[j]) span(class = "sb-real", style = sprintf("width:%.1f%%", 100 * n_real[j] / mx)),
                         if (n_guess[j]) span(class = "sb-guess", style = sprintf("width:%.1f%%", 100 * n_guess[j] / mx))),
                    span(class = "shelf-n", n_real[j] + n_guess[j]))
      })),
      if (unc > 0) div(class = "noshelf",
        p(sprintf("\U0001F4E6 %d foods have no shelf yet. ", unc),
          tags$a(href = "#", `data-input` = "shelf", `data-value` = "Uncategorised", "Show them")),
        if (length(guessed)) p(class = "hint", sprintf(paste(
          "The app guessed a shelf for %d of them (striped): the 5 approved foods with the most alike %s vote.",
          "Tested on %d approved foods: when the app makes a guess (%d%% of them), it is right %d%% of the time.",
          "It is a guess: you decide."),
          length(guessed), if (ds() == "text") "name" else "numbers", tst$n, round(100 * tst$shown / tst$n), round(100 * tst$right / max(1, tst$shown)))))
    )
  })

  # ---- how sure is the app ---------------------------------------------
  output$howsure_lead <- renderUI({
    p(class = "hint", "Every food to check is in one of these bars. Tap a bar to see its foods in the list. ",
      span(class = "key k-copy", "Orange"), " = could be a copy. ",
      span(class = "key k-new", "Green"), " = looks new. ",
      "The dashed line moves when you change ", strong("How strict?"), " at the top.")
  })
  output$score_hist <- renderD3({
    b <- sim()$best; text <- ds() == "text"
    list(scores = I(b$best_score[b$comparable]), known = I(if (text) MODEL$known else numeric(0)),
         threshold = threshold(), min_x = if (text) 0 else 0.6, band = band()$x0,
         xlab = if (text) "Chance it is the same food as its best match →" else "How alike the numbers are →")
  })
  output$howsure <- renderUI({
    th <- threshold()
    # "Are there many similar products?" for all foods at once
    b <- sim()$best; ok <- b$comparable
    n_above <- rowSums(sim()$score[b$id[ok], , drop = FALSE] >= th, na.rm = TRUE)
    many <- p(class = "many", strong("Are there many look-alikes? "),
              sprintf("At this setting, %d food%s %s none above the line, %d %s one, and %d %s more than one%s.",
                      sum(n_above == 0), if (sum(n_above == 0) == 1) "" else "s", if (sum(n_above == 0) == 1) "has" else "have",
                      sum(n_above == 1), if (sum(n_above == 1) == 1) "has" else "have",
                      sum(n_above > 1), if (sum(n_above > 1) == 1) "has" else "have",
                      if (any(n_above > 1)) sprintf(" (at most %d)", max(n_above)) else ""))
    tagList(many, if (ds() == "text") {
      pr <- model_proof(MODEL, th)
      verdict <- if (pr$p < 0.05 && pr$b > pr$c) c("ok", "\u2705 Better than the old rule, and not by luck.")
                 else if (pr$b > pr$c) c("maybe", "\U0001F937 A bit better than the old rule, but this could be luck.")
                 else c("maybe", "\U0001F937 Not better than the old rule at this setting.")
      tagList(
        div(class = "proof",
            div(class = "proof-cell good", div(class = "proof-num", sprintf("%d of %d", pr$found, pr$n)),
                div(class = "proof-lab", "known copies found now"),
                div(class = "proof-ci", sprintf("95%% sure the real rate is %d–%d%%", round(100 * pr$lo), round(100 * pr$hi)))),
            div(class = "proof-cell", div(class = "proof-num", sprintf("%d of %d", pr$old, pr$n)),
                div(class = "proof-lab", "with our old fixed rule"),
                div(class = "proof-ci", sprintf("%d%%", round(100 * pr$old / pr$n))))),
        div(class = paste("fair", verdict[1]), strong(verdict[2]),
            sprintf(" On the same %d pairs, the app found %d copies the old rule missed, and missed %d that the old rule found (exact McNemar test, %s).",
                    pr$n, pr$b, pr$c, p_words(pr$p))),
        p(class = "hint", sprintf("False alarms (foods called a copy that are not): %.1f%% now, %.1f%% with the old rule, out of %d pairs we know are different.",
                                  100 * pr$fa, 100 * pr$fa_old, pr$n_neg)),
        p(class = "hint", sprintf(paste(
          "How do we know? %d pairs of approved foods share a barcode, so they are surely copies (the little lines under the chart).",
          "The app learned from them how much the name, the brand and the shelf matter.",
          "It was tested fairly: every pair got its score from a version of the app that never saw that pair (5-fold cross-validation).",
          "Easier = more copies found, but more false alarms. Stricter = fewer false alarms, but more copies slip through."), pr$n)))
    } else {
      # both sides of "How strict?", measured on test copies (R/tradeoff.R)
      x <- tradeoff_at(NUM_TRADEOFF, th)
      lv <- STRICTNESS$numeric; cur <- input$strict %||% "normal"
      at <- lapply(lv, function(t) tradeoff_at(NUM_TRADEOFF, t))
      cell <- function(k, v) tags$td(class = if (k == cur) "on", v)
      tagList(
        div(class = "proof",
            div(class = "proof-cell good", div(class = "proof-num", sprintf("%d of %d", x$found, x$n)),
                div(class = "proof-lab", "test copies found"),
                div(class = "proof-ci", sprintf("95%% sure the real rate is %d–%d%%", round(100 * x$lo), round(100 * x$hi)))),
            div(class = "proof-cell", div(class = "proof-num", pct(x$fa)),
                div(class = "proof-lab", "false alarms"),
                div(class = "proof-ci", sprintf("approved foods that get a look-alike above the line (of %d)", x$n_neg)))),
        tags$table(class = "cmp trade",
          tags$thead(tags$tr(tags$th("How strict?"), lapply(names(lv), function(k)
            tags$th(class = if (k == cur) "on", sprintf("%s (%d%%)", cap(k), round(100 * lv[[k]])))))),
          tags$tbody(
            tags$tr(tags$th("Test copies found"), lapply(names(lv), function(k) cell(k, pct(at[[k]]$found / at[[k]]$n)))),
            tags$tr(tags$th("False alarms"), lapply(names(lv), function(k) cell(k, pct(at[[k]]$fa)))))),
        p(class = "hint", sprintf(paste(
          "How do we know? These foods have no name or barcode, so there are no known copies. So we made %d test copies:",
          "approved foods typed in again, with every number up to %d%% off and rounded like on a real label.",
          "A false alarm is an approved food that the app would call a copy of another approved food.",
          "Some of those are real copies: 316 rows in this file have exactly the same numbers as another row. So the real rate is a bit lower,",
          "but it also means equal numbers are no proof: always check the package."),
          x$n, round(100 * TRADEOFF_NOISE))),
        p(class = "hint", "Easier = more copies found, but more false alarms. Stricter = fewer false alarms, but more copies slip through."))
    })
  })

  # ---- download ---------------------------------------------------------
  output$download <- downloadHandler(
    filename = function() paste0("foodcheck-my-work-", Sys.Date(), ".csv"),
    content = function(file) {
      d <- decisions()
      out <- do.call(rbind, lapply(split(d, d$dataset), function(x) {
        D <- DATA[[x$dataset[1]]]
        data.frame(file = DATASET_NAME[[x$dataset[1]]], food = food_title(D, x$id, x$dataset[1]), id = x$id,
                   decision = unname(DECISION[x$decision]),
                   same_as = ifelse(is.na(x$match_id) | x$match_id == "", "", food_title(D, x$match_id, x$dataset[1])),
                   shelf_guess = { g <- shelf_guesses(x$dataset[1]); i <- match(x$id, g$id)
                                   ifelse(g$show[i] %in% TRUE, g$guess[i], "") },
                   time = x$time, stringsAsFactors = FALSE)
      }))
      # proposed values from the internet, for the new foods (text file)
      if (!is.null(out)) {
        o <- read_online(); keys <- c("energy", "protein", "fat", "carbohydrates", "sugar", "dietary_fiber", "salt")
        for (k in keys) out[[paste0("online_", k)]] <- vapply(out$id, function(i) {
          r <- o[[i]]$res; if (is.null(r)) NA_real_ else r$values$value[r$values$nutrient == NUTRIENTS[[k]]][1] }, numeric(1))
        out$online_source <- vapply(out$id, function(i) o[[i]]$res$url %||% "", "")
      }
      if (is.null(out)) out <- data.frame(file = character(), food = character(), id = character(),
                                          decision = character(), same_as = character(), shelf_guess = character(), time = character())
      utils::write.csv(out, file, row.names = FALSE)
    })
}

shinyApp(ui, server)
