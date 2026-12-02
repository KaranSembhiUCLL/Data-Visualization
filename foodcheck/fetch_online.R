# ---------------------------------------------------------------------------
# fetch_online.R - looks up the new foods (text file) on Open Food Facts and
# saves what it finds in online_values.rds. The app starts this script in the
# background, so the values are ready the next time the dietitian opens it.
# You can also run it yourself:  Rscript fetch_online.R
# ---------------------------------------------------------------------------
suppressMessages(for (f in c("R/clean.R", "R/enrich.R", "R/added.R")) source(f, encoding = "UTF-8"))

lock <- "online_fetch.lock"
writeLines(as.character(Sys.getpid()), lock)

d <- load_text("data/text_food.xlsx")
a <- load_added()
if (!is.null(a) && any(a$dataset == "text")) {
  a <- a[a$dataset == "text", , drop = FALSE]
  d <- rbind(d, do.call(rbind, lapply(seq_len(nrow(a)), function(i)
    make_row(d, "text", a$id[i], as.list(a[i, setdiff(names(a), c("dataset", "id", "time")), drop = FALSE])))))
}
p <- d[d$active == 0, ]
# a food with the same barcode as an approved food is a copy: its values are already known
codes <- unlist(d$barcode_list[d$active == 1])
p <- p[!vapply(p$barcode_list, function(b) any(b %in% codes), logical(1)), ]
todo <- p[!(p$id %in% names(read_online())), ]
message(format(Sys.time()), " - ", nrow(todo), " foods to look up")

fails <- 0
tryCatch({
  for (i in seq_len(nrow(todo))) {
    Sys.setFileTime(lock, Sys.time())   # "still busy"
    res <- tryCatch(lookup_nutrition(todo[i, ]), error = function(e) e)
    if (inherits(res, "error")) {       # not saved, so it is tried again next time
      fails <- fails + 1
      message(i, "/", nrow(todo), " ", todo$name[i], ": ", conditionMessage(res))
      if (fails >= 3) { message("Stopped: no connection. Trying again next time."); break }
      Sys.sleep(20); next
    }
    fails <- 0
    save_online(todo$id[i], res)
    message(i, "/", nrow(todo), " ", todo$name[i], ": ", if (is.null(res)) "nothing found" else res$how)
    Sys.sleep(6)   # be polite: Open Food Facts allows about 10 searches per minute
  }
}, finally = unlink(lock))
message(format(Sys.time()), " - done")
