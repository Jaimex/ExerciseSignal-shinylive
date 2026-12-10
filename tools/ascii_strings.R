# Rewrites non-ASCII characters inside string literals of R/*.R as \uXXXX escapes (R CMD check asks for ASCII code;
# comments keep their characters). The strings are unchanged at run time. Run from the source folder.
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  src <- readLines(f, encoding = "UTF-8", warn = FALSE)
  pd <- getParseData(parse(text = src, keep.source = TRUE)); pd <- pd[pd$token == "STR_CONST", ]
  pd <- pd[order(pd$line1, pd$col1, decreasing = TRUE), ]; n <- 0
  for (i in seq_len(nrow(pd))) {
    if (pd$line1[i] != pd$line2[i]) stop("multi-line string in ", f, " line ", pd$line1[i])
    ln <- src[pd$line1[i]]; ch <- strsplit(ln, "")[[1]]
    s <- paste(ch[pd$col1[i]:pd$col2[i]], collapse = "")
    if (!grepl("[^\x01-\x7f]", s, perl = TRUE)) next
    cp <- utf8ToInt(s); s2 <- paste(vapply(cp, function(k) if (k < 128) intToUtf8(k) else if (k < 65536) sprintf("\\u%04x", k) else sprintf("\\U%08x", k), ""), collapse = "")
    src[pd$line1[i]] <- paste0(if (pd$col1[i] > 1) paste(ch[1:(pd$col1[i] - 1)], collapse = "") else "", s2,
                               if (pd$col2[i] < length(ch)) paste(ch[(pd$col2[i] + 1):length(ch)], collapse = "") else "")
    n <- n + 1
  }
  if (n) { writeLines(src, f, useBytes = TRUE); message(f, ": ", n, " strings escaped") }
}
