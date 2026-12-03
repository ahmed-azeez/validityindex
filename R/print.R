# Printing and interpretation ---------------------------------------------

.f2 <- function(x) { r <- round(x + sign(x) * 1e-9, 2); r[!is.na(r) & r == 0] <- 0; ifelse(is.na(x), "-", formatC(r, format = "f", digits = 2)) }
.f3 <- function(x) ifelse(is.na(x), "-", formatC(x, format = "f", digits = 3))

.labels <- function(type) {
  switch(type,
    cvi = list(name = "Content Validity Index (CVI)", I = "I-CVI", AVE = "S-CVI/Ave",
               UA = "S-CVI/UA", rater = "expert", raters = "experts"),
    fvi = list(name = "Face Validity Index (FVI)", I = "I-FVI", AVE = "S-FVI/Ave",
               UA = "S-FVI/UA", rater = "rater", raters = "raters"),
    cvr = list(name = "Content Validity Ratio (CVR, Lawshe)", I = "CVR",
               rater = "expert", raters = "experts"))
}

.list_items <- function(x, n = 6) {
  if (length(x) <= n) paste(x, collapse = ", ") else
    paste0(paste(x[seq_len(n)], collapse = ", "), " and ", length(x) - n, " more")
}

# Plain-language interpretation lines (used by print and report)
.interpret <- function(x) {
  L <- .labels(x$type); it <- x$items; s <- x$summary; out <- character(0)
  rv <- it$Item[it$Decision == "Revise"]; el <- it$Item[it$Decision == "Eliminate"]
  if (x$type == "cvr") {
    cr <- x$critical
    if (is.na(cr$ne_critical)) {
      out <- c(out, paste0("With ", x$N, " experts no item can reach significance; use at least 5 experts."))
    } else {
      out <- c(out, paste0("An item is retained when at least ", cr$ne_critical, " of ", x$N,
                           " experts rate it essential (CVR >= ", .f3(cr$cvr_critical), ")."))
    }
    if (s$retained == x$K) out <- c(out, "All items reached the critical value.")
    if (length(rv)) out <- c(out, paste0("Revise (positive but not significant CVR): ", .list_items(rv), "."))
    if (length(el)) out <- c(out, paste0("Eliminate (CVR <= 0): ", .list_items(el), "."))
    if (!is.na(s$lawshe_cvi)) out <- c(out, paste0("Lawshe's CVI (mean CVR of retained items) = ", .f2(s$lawshe_cvi), "."))
    return(out)
  }
  if (s$retained == x$K) {
    out <- c(out, paste0("All ", x$K, " items meet the ", L$I, " cut-off of ", .f2(x$cutoff), "."))
  }
  if (length(rv)) out <- c(out, paste0("Revise (", L$I, " from 0.70 to below the cut-off): ", .list_items(rv), "."))
  if (length(el)) out <- c(out, paste0("Eliminate or rewrite (", L$I, " below 0.70): ", .list_items(el), "."))
  ave_ok <- round(s$ave, 2) >= 0.90; ua_ok <- round(s$ua, 2) >= 0.80
  out <- c(out, paste0(L$AVE, " = ", .f2(s$ave),
                       if (ave_ok) " meets the 0.90 benchmark (excellent)." else " is below the 0.90 benchmark."))
  out <- c(out, paste0(L$UA, " = ", .f2(s$ua),
                       if (ua_ok) " meets the 0.80 benchmark." else
                         if (x$N >= 10 && ave_ok) paste0(" is below 0.80; with ", x$N, " ", L$raters,
                           " this strict index is expected to be lower, so rely on ", L$AVE, ".") else
                           " is below 0.80; check items without full agreement."))
  if (x$type == "cvi") {
    poor <- it$Item[it$Kappa < 0.60]
    out <- c(out, if (length(poor)) paste0("Modified kappa below 0.60 (fair/poor): ", .list_items(poor), ".") else
      paste0("All items have modified kappa >= 0.60; ", s$kappa_excellent, " of ", x$K, " are excellent (> 0.74)."))
  }
  rp <- x$rater_prop
  if (max(rp) - min(rp) >= 0.4) out <- c(out, paste0("Raters differ a lot (", .f2(min(rp)), " to ", .f2(max(rp)),
                                                     " of items rated positively); check that every rater understood the scale."))
  out
}

#' @export
print.validity_index <- function(x, ...) {
  L <- .labels(x$type); it <- x$items
  cat("\n", L$name, "\n", strrep("-", nchar(L$name)), "\n", sep = "")
  if (x$type == "cvr") {
    cr <- x$critical
    cat(x$N, " experts | ", x$K, " items | critical CVR = ", .f3(cr$cvr_critical),
        " (needs ", cr$ne_critical, " 'essential' ratings; exact test, alpha = ", x$alpha, ")\n\n", sep = "")
    tab <- data.frame(Item = it$Item, Essential = paste0(it$Essential, "/", it$N),
                      CVR = .f2(it$CVR), Decision = it$Decision)
  } else {
    cat(x$N, " ", L$raters, " | ", x$K, " items | ", L$I, " cut-off = ", .f2(x$cutoff),
        " (", x$cutoff_note, ")\n\n", sep = "")
    tab <- data.frame(Item = it$Item, Agree = paste0(it$Agree, "/", it$N), Index = .f2(it[[4]]))
    names(tab)[3] <- L$I
    if (x$type == "cvi") { tab$Kappa <- .f2(it$Kappa); tab$`Kappa rating` <- it$Kappa_rating }
    tab$UA <- it$UA; tab$Decision <- it$Decision
  }
  print(tab, row.names = FALSE, right = FALSE)
  s <- x$summary
  cat("\nScale level\n")
  if (x$type == "cvr") {
    cat("  Mean CVR (all items)  = ", .f2(s$mean_cvr), "\n", sep = "")
    cat("  Lawshe's CVI          = ", .f2(s$lawshe_cvi), "  (mean CVR of retained items)\n", sep = "")
  } else {
    cat("  ", formatC(L$AVE, width = -10), "= ", .f2(s$ave), "  (benchmark >= 0.90)\n", sep = "")
    cat("  ", formatC(L$UA, width = -10), "= ", .f2(s$ua), "  (benchmark >= 0.80)\n", sep = "")
  }
  cat("  Items retained: ", s$retained, " of ", x$K, "  | revise: ", s$revise,
      " | eliminate: ", s$eliminate, "\n", sep = "")
  cat("\nInterpretation\n")
  for (l in .interpret(x)) cat(strwrap(l, width = 78, initial = "  * ", exdent = 4), sep = "\n")
  cat("\nNext:  plot(result)   plot(result, \"all\")   report(result)   save_results(result, \"results.xlsx\")\n\n")
  invisible(x)
}

#' @export
summary.validity_index <- function(object, ...) {
  s <- object$summary
  data.frame(Measure = names(s), Value = unlist(lapply(s, function(v) if (is.na(v)) NA else round(v, 3))),
             row.names = NULL)
}
