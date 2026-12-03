# ---------------------------------------------------------------------------
# barcode.R - does the barcode of a new food (text file) look real?
# Every EAN/UPC barcode ends with a check digit: weights 3,1,3,1,... from the
# right, and the sum must end on 0. A wrong check digit = a scan or typing
# error. Also: letters in the code, an unusual length, a GS1 code with extra
# data (date, batch) instead of a barcode, and test entries.
# The checks use the barcode cell as it was typed (before clean.R splits it).
# ---------------------------------------------------------------------------

gtin_valid <- function(code) {
  x <- as.integer(strsplit(code, "")[[1]])
  body <- rev(x[-length(x)])
  (10 - sum(body * rep(c(3, 1), length.out = length(body))) %% 10) %% 10 == x[length(x)]
}

# one barcode -> NULL (fine) or c(level, sentence); level "bad" = can't be right, "odd" = check it
barcode_problem <- function(code) {
  q <- paste0("“", code, "”")
  if (grepl("^\\(01\\)", code)) code <- gsub("[()]", "", code)   # GS1 as printed: "(01)...(17)..."
  if (!grepl("^[0-9]+$", code))
    return(c("bad", sprintf("The barcode %s has letters or signs in it, so it can't be a real barcode.", q)))
  n <- nchar(code)
  if (n > 16 && startsWith(code, "01")) {         # GS1: "01" + 14-digit barcode + extra data
    inner <- substr(code, 3, 16)
    if (!gtin_valid(inner))
      return(c("bad", sprintf("The barcode %s is a long GS1 code, and the barcode inside it (%s) has a wrong last digit.", q, inner)))
    return(c("odd", sprintf("The barcode %s is a long GS1 code with extra data (like a date or a batch). The real barcode inside it is %s.", q, inner)))
  }
  if (!n %in% c(8, 12, 13, 14))
    return(c("odd", sprintf("The barcode %s has %d digits. Real barcodes have 8, 12, 13 or 14.", q, n)))
  if (!gtin_valid(code))
    return(c("bad", sprintf("The last digit of the barcode %s doesn't fit the others (check digit). It was probably scanned or typed wrong.", q)))
  NULL
}

# rows: foods of the text file -> one row per problem (id, kind, level, text)
text_checks <- function(rows) {
  out <- list()
  add <- function(id, kind, level, text)
    out[[length(out) + 1]] <<- data.frame(id = id, kind = kind, level = level, text = text, stringsAsFactors = FALSE)
  for (i in seq_len(nrow(rows))) {
    if (isTRUE(grepl("\\btest\\b", rows$name[i], ignore.case = TRUE)))
      add(rows$id[i], "test", "bad", "The name looks like a test entry, not a real food.")
    b <- rows$barcode[i]
    if (is.na(b) || !nzchar(trimws(b))) next
    for (code in unique(trimws(unlist(strsplit(b, "[;,/ ]+"))))) {
      if (!nzchar(code)) next
      pr <- barcode_problem(code)
      if (!is.null(pr)) add(rows$id[i], "barcode", pr[1], pr[2])
    }
  }
  if (!length(out)) return(data.frame(id = character(), kind = character(), level = character(), text = character()))
  do.call(rbind, out)
}
