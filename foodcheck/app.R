# ===========================================================================
# FoodCheck - Team F8
# One dashboard that helps a dietitian check new foods, one by one:
#   is it a food we already have (copy), a new food, or is something wrong?
# Run with:  shiny::runApp()
# ===========================================================================
library(shiny)
library(bslib)

for (f in list.files("R", full.names = TRUE)) source(f, encoding = "UTF-8")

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
QUALITY <- quality_issues(DATA$numeric)
WRONG_IDS <- unique(QUALITY$id[QUALITY$severity %in% c("Impossible", "Suspicious")])
DATASET_NAME <- c(text = "Foods with a name", numeric = "Foods with only numbers")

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
  db        <- reactive(DATA[[ds()]])
  sim       <- reactive(SIM[[ds()]])
  threshold <- reactive(STRICTNESS[[ds()]][[input$strict %||% "normal"]])
  search    <- debounce(reactive(tolower(trimws(input$search %||% ""))), 250)

  decisions <- reactiveVal(load_decisions())
  sel_item  <- reactiveVal(NULL)   # the food we are looking at
  sel_match <- reactiveVal(NULL)   # the food from the list we compare it with
  filt      <- reactiveVal("todo")
  shelf     <- reactiveVal(NULL)
  web       <- reactiveVal(NULL)   # online lookup result

  observeEvent(input$dataset, {
    sel_item(NULL); sel_match(NULL); filt("todo"); shelf(NULL); web(NULL)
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
    rank <- c(wrong = 1, copy = 2, new = 3, info = 4)[f$status]
    f[order(rank, -ifelse(is.na(f$score), 0, f$score)), ]
  })

  visible <- reactive({
    f <- foods(); k <- filt()
    f <- if (k == "done") f[!is.na(f$decision), ]
         else if (k == "todo") f[is.na(f$decision), ]
         else f[is.na(f$decision) & f$status == k, ]
    if (!is.null(shelf())) {
      d <- db(); cl <- d$cat_list[match(f$id, d$id)]
      f <- f[vapply(cl, function(c) shelf() %in% c, logical(1)), ]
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
  observe({   # there is always a food on screen
    f <- foods(); v <- visible(); s <- sel_item()
    if (is.null(s) || !(s %in% f$id)) pick(if (nrow(v)) v$id[1] else NULL)
  })

  # ---- filters ----------------------------------------------------------
  observeEvent(input$filter, filt(if (identical(input$filter, filt())) "todo" else input$filter))
  observeEvent(input$shelf, shelf(if (identical(input$shelf, shelf())) NULL else input$shelf))
  observeEvent(input$clear_shelf, shelf(NULL))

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
  observeEvent(input$undo, { req(sel_item()); set_decision(sel_item(), NULL) })

  # ---- online lookup (text file only) -----------------------------------
  observeEvent(input$lookup, {
    id <- sel_item(); req(ds() == "text", id)
    item <- db()[db()$id == id, ]
    res <- withProgress(message = "Looking for this food online…",
                        tryCatch(lookup_nutrition(item), error = function(e) list(error = conditionMessage(e))))
    web(list(id = id, res = res))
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
                p(class = "hint", msg))),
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
                                           "\U0001F5C2 ", if (shelf() == "Uncategorised") "No shelf" else cap(shelf()), " ×"))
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
              p("It looks like ", strong(me$best_title), "."),
              meter,
              if (!text) p(class = "tipline", "\U0001F4A1 Careful: two different foods can have the same numbers. Check the package."))
        else
          div(class = "verdict v-new", h3("This looks like a new food"),
              p("Nothing in the list looks the same. The closest is ", strong(me$best_title), "."),
              meter)
      })

    # the three big buttons
    sugg <- me$status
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

    # side by side
    compare <- if (!is.null(C) || !text) {
      if (text) {
        s <- function(a, b, m = "cosine") if (is.na(a) || is.na(b)) NA else stringdist::stringsim(a, b, method = m, q = 3)
        name_s <- max(s(P$name_norm, C$name_norm), s(P$name_norm, C$remarks_norm), na.rm = TRUE)
        code_same <- if (!length(P$barcode_list[[1]]) || !length(C$barcode_list[[1]])) NA else as.numeric(any(P$barcode_list[[1]] %in% C$barcode_list[[1]]))
        cat_same <- if (any(c(P$cat_list[[1]], C$cat_list[[1]]) == "Uncategorised")) NA else as.numeric(any(P$cat_list[[1]] %in% C$cat_list[[1]]))
        brand_s <- s(P$brand_norm, C$brand_norm, "jw")
        rows <- list(
          c("Name", e(P$name), e(C$name), mark(name_s)),
          c("French name", e(P$remarks), e(C$remarks), mark(s(P$remarks_norm, C$remarks_norm))),
          c("Brand", e(P$brands), e(C$brands), mark(brand_s)),
          c("Barcode", e(P$barcode), e(C$barcode), mark(code_same)),
          c("Shelf", e(cap(P$categories)), e(cap(C$categories)), mark(cat_same)))
        why <- if (bc) "They have the same barcode, so it is surely the same food."
               else sprintf("The names %s, and %s.",
                            if (name_s >= .8) "look a lot alike" else if (name_s >= .5) "look a bit alike" else "do not look alike",
                            if (is.na(brand_s)) "we don't know one of the brands" else if (brand_s >= .9) "the brand is the same" else "the brand is different")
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
        rows <- c(list(c("Shelf", e(cap(P$categories)), if (is.null(C)) "" else e(cap(C$categories)), "<td></td>"),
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
          p(class = "hint", "Tap one to compare it instead."),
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
      w <- web(); res <- if (!is.null(w) && identical(w$id, id)) w$res else "none"
      body <- if (identical(res, "none")) NULL
        else if (is.null(res)) p(class = "why", "\U0001F937 We found nothing online for this food. Type the values from the package.")
        else if (!is.null(res$error)) p(class = "why bad", "We could not reach the website. Is the internet on?")
        else {
          v <- res$values; kcal <- v$value[v$nutrient == NUTRIENTS[["energy"]]]
          v <- v[v$nutrient != NUTRIENTS[["energy"]] & !is.na(v$value), ]
          unit <- ifelse(grepl("mg", v$nutrient), "", " g")
          div(class = "facts",
              div(class = "facts-head", div(div(class = "facts-name", res$product),
                                            div(class = "hint", "Found by ", res$how, " · ", tags$a(href = res$url, target = "_blank", "see the source ↗"))),
                  div(class = "facts-kcal", span(fmt(kcal, 0)), "kcal")),
              HTML(macro_bar(list(carbohydrates = v$value[v$nutrient == NUTRIENTS[["carbohydrates"]]][1],
                                  fat = v$value[v$nutrient == NUTRIENTS[["fat"]]][1],
                                  protein = v$value[v$nutrient == NUTRIENTS[["protein"]]][1]))),
              HTML(paste0('<table class="cmp facts-tbl">', paste0(sprintf("<tr><th>%s</th><td>%s%s</td></tr>", v$nutrient, fmt(v$value), unit), collapse = ""), "</table>")),
              p(class = "hint", "Per 100 g. These numbers are a proposal: check them before you use them."))
        }
      div(class = "online", h3("Find its nutrition values online"),
          p(class = "hint", "We look on Open Food Facts: first with the barcode, then with the name and brand."),
          tags$button(class = "btn-soft", `data-input` = "lookup", `data-value` = id, "\U0001F50E Look it up"),
          body)
    } else if (me$status == "new")
      p(class = "hint online", "Foods with only numbers have no name or barcode, so we can't look them up online.")

    tagList(head, decided, tip, actions, compare, others, online)
  })

  # ---- shelves ----------------------------------------------------------
  output$shelves <- renderUI({
    f <- foods(); todo <- f[is.na(f$decision), ]; d <- db()
    cl <- unlist(d$cat_list[match(todo$id, d$id)])
    if (!length(cl)) return(p(class = "hint", "Nothing left to check."))
    tab <- sort(table(cl), decreasing = TRUE)
    unc <- if ("Uncategorised" %in% names(tab)) tab[["Uncategorised"]] else 0
    tab <- head(tab[names(tab) != "Uncategorised"], 8)
    mx <- max(c(tab, 1))
    tagList(
      if (length(tab)) div(class = "shelves", lapply(names(tab), function(k)
        tags$button(class = paste0("shelf", if (identical(shelf(), k)) " on" else ""),
                    `data-input` = "shelf", `data-value` = k,
                    span(class = "shelf-name", cap(k)),
                    span(class = "shelf-bar", span(style = sprintf("width:%.0f%%", 100 * tab[[k]] / mx))),
                    span(class = "shelf-n", tab[[k]])))),
      if (unc > 0) p(class = "noshelf", sprintf("\U0001F4E6 %d foods have no shelf yet. ", unc),
                     tags$a(href = "#", `data-input` = "shelf", `data-value` = "Uncategorised", "Show them")))
  })

  # ---- how sure is the app ---------------------------------------------
  output$howsure_lead <- renderUI({
    p(class = "hint", "Every food to check is in one of these bars. ",
      span(class = "key k-copy", "Orange"), " = could be a copy. ",
      span(class = "key k-new", "Green"), " = looks new. ",
      "The dashed line moves when you change ", strong("How strict?"), " at the top.")
  })
  output$score_hist <- renderD3({
    b <- sim()$best; text <- ds() == "text"
    list(scores = I(b$best_score[b$comparable]), known = I(if (text) MODEL$known else numeric(0)),
         threshold = threshold(), min_x = if (text) 0 else 0.6,
         xlab = if (text) "Chance it is the same food as its best match →" else "How alike the numbers are →")
  })
  output$howsure <- renderUI({
    th <- threshold()
    if (ds() == "text") {
      k <- MODEL$known; n <- length(k)
      found <- sum(k >= th); old <- sum(MODEL$known_old >= 0.8)
      tagList(
        div(class = "proof",
            div(class = "proof-cell good", div(class = "proof-num", sprintf("%d of %d", found, n)),
                div(class = "proof-lab", "known copies found now")),
            div(class = "proof-cell", div(class = "proof-num", sprintf("%d of %d", old, n)),
                div(class = "proof-lab", "with our old fixed rule"))),
        p(class = "hint", sprintf(paste(
          "How do we know? %d pairs of approved foods share a barcode, so they are surely copies (the little lines under the chart).",
          "The app learned from them how much the name, the brand and the shelf matter, and was tested on pairs it had not seen.",
          "Easier = more copies found, but more false alarms. Stricter = fewer false alarms, but more copies slip through."), n)))
    } else {
      p(class = "hint", "These foods have only numbers, no name or barcode. Different foods can have the same numbers: 316 rows in this file have exactly the same numbers as another row. So the app can only give a hint here: always check the package.")
    }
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
                   time = x$time, stringsAsFactors = FALSE)
      }))
      if (is.null(out)) out <- data.frame(file = character(), food = character(), id = character(),
                                          decision = character(), same_as = character(), time = character())
      utils::write.csv(out, file, row.names = FALSE)
    })
}

shinyApp(ui, server)
