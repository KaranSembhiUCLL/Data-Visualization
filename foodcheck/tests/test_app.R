# ---------------------------------------------------------------------------
# tests/test_app.R - checks the whole dashboard (server side) without a browser
# Run from the app folder:   Rscript tests/test_app.R
# Your decisions.csv / added_foods.csv / online_values.rds are put back afterwards.
# Set FOODCHECK_TEST_ONLINE=1 to also test a real Open Food Facts lookup.
# ---------------------------------------------------------------------------
suppressMessages(library(shiny))
Sys.setenv(FOODCHECK_NO_FETCH = "1")

# ---- keep the user's files safe
keep <- c("decisions.csv", "added_foods.csv")
backup <- tempfile(); dir.create(backup)
for (f in keep) if (file.exists(f)) file.copy(f, file.path(backup, f))
online_before <- if (file.exists("online_values.rds")) names(readRDS("online_values.rds")) else character(0)
restore <- function() {
  for (f in keep) { unlink(f); if (file.exists(file.path(backup, f))) file.copy(file.path(backup, f), f) }
  if (file.exists("online_values.rds")) {     # drop only what the test added (the background job may write too)
    o <- readRDS("online_values.rds"); test_ids <- setdiff(names(o), online_before)
    test_ids <- test_ids[grepl("^T9[89]", test_ids)]
    if (length(test_ids)) { o[test_ids] <- NULL; saveRDS(o, "online_values.rds") }
  }
}

n_ok <- 0; n_bad <- 0
check <- function(what, ok) {
  ok <- isTRUE(ok)
  if (ok) n_ok <<- n_ok + 1 else n_bad <<- n_bad + 1
  cat(if (ok) "  ✓ " else "  ✗ FAILED: ", what, "\n", sep = "")
}
html <- function(x) as.character(x$html)
section <- function(t) cat("\n", t, "\n", sep = "")

tryCatch(testServer(".", {
  session$setInputs(dataset = "text", strict = "normal", search = "")
  # app-level objects (DATA, SIM, ... change when a food is added, so always read them live)
  appenv <- environment(pick)
  for (nm in c("DATA", "SIM", "MODEL", "SHELF", "NUM_TRADEOFF")) local({ n <- nm; makeActiveBinding(n, function() get(n, envir = appenv), parent.frame(2)) })
  for (fn in c("match_points", "read_online", "online_found", "gtin_valid", "barcode_problem", "tradeoff_at", "pct", "STRICTNESS"))
    assign(fn, get(fn, envir = appenv))

  # ------------------------------------------------------------------ data
  section("1. Data and model")
  check("text file: 152 foods to check", nrow(foods()) == 152)
  check("the two files are not merged", !any(DATA$text$id %in% DATA$numeric$id))
  check("model learned from 117 known copies", length(MODEL$known) == 117)
  b <- SIM$text$best; nb <- b[!b$barcode_match, ]
  same <- vapply(seq_len(nrow(nb)), function(i) {
    m <- match_points(MODEL, DATA$text[DATA$text$id == nb$id[i], ], DATA$text[DATA$text$id == nb$best_id[i], ])
    abs(m$chance - nb$best_score[i]) < 1e-9 }, logical(1))
  check(sprintf("'Why' points give exactly the model score (%d/%d foods)", sum(same), length(same)), all(same))
  check("11 foods share a barcode with an approved food", sum(b$barcode_match) == 11)

  # ---------------------------------------------------------- strictness
  section("2. How strict?")
  n_copy <- sapply(c("easy", "normal", "strict"), function(k) { session$setInputs(strict = k); sum(foods()$status == "copy") })
  check(sprintf("easy > normal > strict copies (%s)", paste(n_copy, collapse = " > ")), n_copy[1] > n_copy[2] && n_copy[2] > n_copy[3])
  session$setInputs(strict = "strict")
  check("strict: app honestly says it is not better", grepl("Not better|could be luck", html(output$howsure)))
  session$setInputs(strict = "normal")
  h <- html(output$howsure)
  check("normal: 65 of 117 found, McNemar p < 0.001", grepl("65 of 117", h) && grepl("p &lt; 0.001|p < 0.001", h))
  check("normal: confidence interval shown", grepl("46–65%", h))
  hd <- output$score_hist
  check("histogram gets 152 scores, 117 known copies and the line", length(hd$scores) == 152 && length(hd$known) == 117 && hd$threshold == 0.35)

  # ------------------------------------------------------------- outputs
  section("3. Every part of the page shows")
  for (o in c("summary", "chips", "food_list", "detail", "shelves", "howsure_lead", "howsure"))
    check(paste("output", o), nchar(html(output[[o]])) > 50)
  check("ring + 'To check − Done = Left'", grepl("ring", html(output$summary)) && grepl("Left", html(output$summary)))
  check("online values line in the top card", grepl("Values found online", html(output$summary)))

  # ------------------------------------------------------------- filters
  section("4. Filters (tiles, chips, shelves, histogram bars, search)")
  session$setInputs(filter = "copy"); v <- visible()
  check("tile 'Could be a copy' shows only copies", nrow(v) > 0 && all(v$status == "copy"))
  session$setInputs(filter = "copy")
  check("tapping it again shows all to do", filt() == "todo" && nrow(visible()) == sum(is.na(foods()$decision)))
  session$setInputs(filter = "new"); check("chip 'New' works", all(visible()$status == "new")); session$setInputs(filter = "new")
  sh <- names(sort(table(unlist(DATA$text$cat_list[DATA$text$active == 0])), decreasing = TRUE))[2]
  session$setInputs(shelf = sh); v <- visible()
  check(sprintf("shelf '%s' shows only its foods, guessed ones too (%d)", sh, nrow(v)),
        nrow(v) > 0 && all(vapply(shelves_of(v$id), function(c) sh %in% c, logical(1))))
  check("shelf chip appears", grepl("clear_shelf", html(output$chips)))
  session$setInputs(clear_shelf = "x"); check("shelf chip clears the filter", is.null(shelf()))
  session$setInputs(score_hist_click = list(x0 = 0.35, x1 = 0.4, first = FALSE, last = FALSE, n = 1)); v <- visible()
  check(sprintf("histogram bar 35-40%% filters the list (%d foods)", nrow(v)), nrow(v) > 0 && all(v$score >= 0.35 & v$score < 0.4))
  check("selected food follows the filter", sel_item() %in% v$id)
  check("bar is highlighted in the chart", isTRUE(abs(output$score_hist$band - 0.35) < 1e-9))
  session$setInputs(score_hist_click = list(x0 = 0.35, x1 = 0.4, first = FALSE, last = FALSE, n = 2))
  check("tapping the bar again removes the filter", is.null(band()))
  session$setInputs(score_hist_click = list(x0 = 0, x1 = 0.05, first = TRUE, last = FALSE, n = 3)); n_low <- nrow(visible())
  session$setInputs(clear_band = "x"); check("first bar + chip × work", n_low > 0 && is.null(band()))
  session$setInputs(search = "kip"); session$elapse(300); v <- visible()
  check(sprintf("search 'kip' (%d foods)", nrow(v)), nrow(v) > 0 && all(grepl("kip", tolower(paste(v$title, v$sub, v$best_title)))))
  session$setInputs(search = ""); session$elapse(300)

  # ------------------------------------------------------- every food
  section("5. The detail of EVERY food opens without errors")
  for (d in c("text", "numeric")) {
    session$setInputs(dataset = d)
    ids <- foods()$id; bad <- character(0)
    for (id in ids) {
      session$setInputs(pick = id)
      h <- tryCatch(html(output$detail), error = function(e) "ERROR")
      if (h == "ERROR" || !grepl("What do you say", h)) bad <- c(bad, id)
    }
    check(sprintf("%s: %d of %d foods open fine", d, length(ids) - length(bad), length(ids)), !length(bad))
  }
  session$setInputs(dataset = "text")
  f <- foods(); id <- f$id[f$status == "copy" & !f$barcode][1]; session$setInputs(pick = id); h <- html(output$detail)
  check("copy: points box + 'needed 74'", grepl("pts-bar", h) && grepl("needed 74", h))
  check("copy: how many foods are above the line", grepl("above the line", h))
  check("side by side table", grepl("Side by side", h))
  oth <- names(sort(SIM$text$score[id, ], decreasing = TRUE))[3]
  session$setInputs(pick_match = oth); check("tapping another look-alike compares with it", sel_match() == oth && grepl("on\"", html(output$detail)))
  session$setInputs(dataset = "numeric"); f <- foods()
  session$setInputs(pick = f$id[f$status == "wrong"][1]); check("numeric: wrong numbers are explained", grepl("can't be right", html(output$detail)))
  session$setInputs(pick = f$id[f$status == "info"][1]); check("numeric: not enough info", grepl("don't know enough", html(output$detail)))
  check("numeric: 4 tiles", lengths(regmatches(html(output$summary), gregexpr("tile-num", html(output$summary)))) == 4)
  session$setInputs(dataset = "text")
  check("changing the file resets the filters", filt() == "todo" && is.null(shelf()) && is.null(band()))

  # ----------------------------------------------------------- decisions
  section("6. Deciding, undo and download")
  session$setInputs(filter = "copy"); session$setInputs(filter = "copy")
  todo <- foods(); todo <- todo$id[is.na(todo$decision)]; first <- visible()$id[1]
  session$setInputs(pick = first); session$setInputs(decide = "copy")
  check("decision is saved in decisions.csv", any(read.csv("decisions.csv")$id == first))
  check("next food opens by itself", sel_item() != first && sel_item() %in% todo)
  check("progress ring counts it", grepl(sprintf(">%d<", length(todo) - 1), html(output$summary)))
  session$setInputs(filter = "done"); session$setInputs(pick = first)
  check("under 'Done': decided banner + undo link", grepl("You said", html(output$detail)) && grepl("undo", html(output$detail)))
  session$setInputs(undo = first); check("undo removes it", !any(read.csv("decisions.csv")$id == first))
  session$setInputs(filter = "done")
  session$setInputs(pick = first); session$setInputs(decide = "new")
  out <- read.csv(output$download)
  check("download has the decision", any(out$id == first & grepl("New food", out$decision)))
  check("download has online value columns + source", all(c("online_energy", "online_source") %in% names(out)))
  session$setInputs(filter = "done"); check("chip 'Done' shows decided foods", first %in% visible()$id)
  session$setInputs(filter = "done")

  # ------------------------------------------------------- add a food
  section("7. Add a new food (= a scan)")
  n0 <- nrow(foods())
  session$setInputs(add_open = 1, new_name = "", add_go = 1); check("empty name is refused", identical(add_error(), "Please type a name."))
  session$setInputs(new_name = "Rijstvellen", new_brand = "So Thai", new_barcode = "", new_shelf = "", new_french = "", add_go = 2)
  f <- foods(); nid <- sel_item()
  check("added food is in the list and on screen", nrow(f) == n0 + 1 && nid == tail(DATA$text$id, 1))
  check("it is checked at once: best match 'Rijstvellen · So Thai'", DATA$text$name[DATA$text$id == f$best_id[f$id == nid]] == "Rijstvellen")
  check("saved in added_foods.csv", any(read.csv("added_foods.csv")$id == nid))
  check("'added by you' label in the list", grepl("added by you", html(output$food_list)))
  session$setInputs(add_open = 2, new_name = "Test", new_brand = "", new_barcode = "8715017720682", new_shelf = "", new_french = "", add_go = 3)
  check("same barcode as an approved food → copy (100%)", foods()$status[foods()$id == sel_item()] == "copy" && foods()$score[foods()$id == sel_item()] == 1)
  session$setInputs(dataset = "numeric")
  session$setInputs(add_open = 3, new_energy = 350, new_protein = 320, new_fat = 1.5, new_satfat = NA, new_carbs = 70,
                    new_sugar = NA, new_fibre = NA, new_salt = NA, new_shelf = "", add_go = 4)
  check("numeric food with 320 g protein → 'Numbers look wrong'", foods()$status[foods()$id == sel_item()] == "wrong")
  session$setInputs(dataset = "text")

  # ---------------------------------------------------- online values
  section("8. Online values")
  o <- read_online(); found <- intersect(online_found(o), DATA$text$id)
  check(sprintf("background job saved values (%d foods so far)", length(found)), length(found) > 0)
  if (length(found)) {
    session$setInputs(pick = found[1]); h <- html(output$detail)
    check("saved values show without pressing a button", grepl("already looked this up", h) && grepl("see the source", h))
    check("'values found' sign in the list", grepl("values found", html(output$food_list)))
  }
  # ----------------------------------------- guessed shelves, barcodes, trade-off
  section("9. Guessed shelves, barcode checks, numeric trade-off, many look-alikes")
  for (d in c("text", "numeric")) {
    t <- SHELF$test[[d]]
    check(sprintf("%s: guessed shelf tested on %d approved foods, right %d%% (always guessing the biggest shelf: %d%%)",
                  d, t$n, round(100 * t$right / t$shown), round(100 * t$baseline)),
          t$right / t$shown > 0.8 && t$right / t$shown > 2 * t$baseline)
  }
  session$setInputs(dataset = "text", filter = "todo")
  g <- guesses(); gid <- g$id[g$show][1]
  check("a food without a shelf gets a guess, most new foods without one do", !is.na(gid) && mean(g$show) > 0.5)
  session$setInputs(pick = gid); h <- html(output$detail)
  check("its detail shows the guess as a guess", grepl("App's guess", h) && grepl("look-alikes (by name)", h, fixed = TRUE))
  check("the guess is not used by the copy model (shelf still 'Unknown')", grepl("Unknown", h))
  hs <- html(output$shelves)
  check("shelf bars: striped part + legend + how good the guess is", grepl("sb-guess", hs) && grepl("guessed by the app", hs) && grepl("Tested on", hs))
  gs <- g$guess[g$id == gid]
  session$setInputs(shelf = gs)
  check("tapping that shelf also shows the food with the guessed shelf", gid %in% visible()$id)
  session$setInputs(clear_shelf = "x")
  check("check digit: 2 real EAN-13 barcodes pass, a wrong last digit fails",
        gtin_valid("4006381333931") && gtin_valid("5901234123457") && !gtin_valid("4006381333932"))
  ck <- checks()
  check("T3842 '44227437': wrong check digit found", any(ck$id == "T3842" & grepl("check digit", ck$text)))
  check("T9148: GS1 code, barcode inside it is shown", any(ck$id == "T9148" & grepl("08718265398924", ck$text)))
  check("letters in a barcode (T2883, T6936)", all(c("T2883", "T6936") %in% ck$id[grepl("letters", ck$text)]))
  check("GS1 printed with brackets is read as GS1", is.null(barcode_problem("(01)08718265398924(17)250119")) ||
        barcode_problem("(01)08718265398924(17)250119")[1] == "odd")
  session$setInputs(pick = "T7606"); h <- html(output$detail)
  check("test entry: explained, and the app's tip is 'Wrong'", grepl("test entry", h) && grepl("a-wrong suggested", h))
  check("the list shows a warning sign", grepl("barcode?", html(output$food_list), fixed = TRUE))
  check("many look-alikes: one sentence for all foods", grepl("Are there many look-alikes", html(output$howsure)))
  session$setInputs(dataset = "numeric")
  at <- lapply(STRICTNESS$numeric, function(t) tradeoff_at(NUM_TRADEOFF, t))
  check(sprintf("numeric: easier = more copies found (%s)", paste(sapply(at, `[[`, "found"), collapse = " > ")),
        at$easy$found > at$normal$found && at$normal$found > at$strict$found)
  check(sprintf("numeric: stricter = fewer false alarms (%s)", paste(sapply(at, function(x) pct(x$fa)), collapse = " > ")),
        at$easy$fa > at$normal$fa && at$normal$fa > at$strict$fa)
  h <- html(output$howsure)
  check("numeric: trade-off shown (test copies found, false alarms, table)", grepl("test copies found", h) && grepl("False alarms", h) && grepl("cmp trade", h))
  check("numeric: many look-alikes sentence", grepl("Are there many look-alikes", h))
  g <- guesses(); session$setInputs(pick = g$id[g$show][1])
  check("numeric: guess from the numbers", grepl("look-alikes (by numbers)", html(output$detail), fixed = TRUE))
  f <- foods(); nog <- intersect(f$id[f$status == "info"], g$id[is.na(g$guess)])[1]
  session$setInputs(pick = nog)
  check("numeric: no guess possible → says there is not enough to compare", !is.na(nog) && grepl("not enough to compare", html(output$detail)))
  session$setInputs(dataset = "text")
  check("download has the guessed shelf", "shelf_guess" %in% names(read.csv(output$download)))

  if (nzchar(Sys.getenv("FOODCHECK_TEST_ONLINE"))) {
    id <- DATA$text$id[DATA$text$name %in% "Yoghourt" & DATA$text$active == 0][1]
    session$setInputs(pick = id, lookup = id)
    check("live lookup on Open Food Facts (barcode)", grepl("barcode", html(output$detail)))
  }
}), error = function(e) { n_bad <<- n_bad + 1; cat("\n  \u2717 TEST STOPPED: ", conditionMessage(e), "\n") })

restore()  # always, also after an error
cat(sprintf("\n%d passed, %d failed\n", n_ok, n_bad))
quit(status = if (n_bad) 1 else 0)
