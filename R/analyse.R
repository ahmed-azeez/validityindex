# Main calculators --------------------------------------------------------

#' Content Validity Index (CVI)
#'
#' Calculates the item-level CVI (I-CVI), the scale-level CVI by the averaging
#' method (S-CVI/Ave) and by universal agreement (S-CVI/UA), and the modified
#' kappa statistic for every item, following Yusoff (2019) and Polit, Beck and
#' Owen (2007).
#'
#' Experts rate each item for relevance on a 4-point scale
#' (1 = not relevant, 2 = somewhat relevant, 3 = quite relevant,
#' 4 = highly relevant). Ratings of 3 or 4 count as "relevant".
#'
#' @param data Your ratings: a data frame (first column = item labels,
#'   then one column per expert), a matrix, or the path to an Excel/CSV file.
#' @param cutoff The minimum acceptable I-CVI. `"auto"` (default) chooses it
#'   from the number of experts: 2 experts 0.80; 3-5 experts 1.00;
#'   6-8 experts 0.83; 9 or more 0.78. You may also give a number, e.g. 0.80.
#' @param items_in `"rows"` (default) if each row is an item, or `"columns"`
#'   if each column is an item and each row is an expert.
#' @param sheet For Excel files, which sheet to read (name or number).
#' @return An object you can print, [plot()][plot.validity_index], pass to
#'   [report()] or [save_results()], or turn into a table with
#'   `as.data.frame()`.
#' @references
#' Yusoff MSB (2019). ABC of content validation and content validity index
#' calculation. Education in Medicine Journal, 11(2), 49-54.
#' \doi{10.21315/eimj2019.11.2.6}
#'
#' Lynn MR (1986). Determination and quantification of content validity.
#' Nursing Research, 35(6), 382-385. \doi{10.1097/00006199-198611000-00017}
#'
#' Polit DF, Beck CT, Owen SV (2007). Is the CVI an acceptable indicator of
#' content validity? Research in Nursing & Health, 30(4), 459-467.
#' \doi{10.1002/nur.20199}
#' @examples
#' res <- cvi(cvi_example)
#' res
#' plot(res)
#' report(res)
#' @export
cvi <- function(data, cutoff = "auto", items_in = "rows", sheet = NULL) {
  p <- .prepare(data, "cvi", items_in, sheet)
  .agree_index(p, "cvi", cutoff)
}

#' Face Validity Index (FVI)
#'
#' Calculates the item-level FVI (I-FVI) and the scale-level FVI by the
#' averaging method (S-FVI/Ave) and universal agreement (S-FVI/UA), following
#' Yusoff (2019).
#'
#' Raters from the target population rate each item for clarity and
#' comprehension on a 4-point scale (1 = not clear and understandable,
#' 2 = somewhat clear, 3 = quite clear, 4 = highly clear and understandable).
#' Ratings of 3 or 4 count as "clear". At least 10 raters are recommended.
#'
#' @inheritParams cvi
#' @param cutoff The minimum acceptable I-FVI. `"auto"` (default) uses 0.83;
#'   give 0.80 for the more lenient criterion.
#' @inherit cvi return
#' @references
#' Yusoff MSB (2019). ABC of response process validation and face validity
#' index calculation. Education in Medicine Journal, 11(3), 55-61.
#' \doi{10.21315/eimj2019.11.3.6}
#' @examples
#' res <- fvi(fvi_example)
#' res
#' plot(res, "donut")
#' @export
fvi <- function(data, cutoff = "auto", items_in = "rows", sheet = NULL) {
  p <- .prepare(data, "fvi", items_in, sheet)
  .agree_index(p, "fvi", cutoff)
}

#' Content Validity Ratio (CVR, Lawshe's method)
#'
#' Calculates Lawshe's CVR for every item and decides whether it is retained
#' using exact one-tailed binomial critical values (Ayre and Scally, 2014).
#'
#' Experts rate each item as 1 = not necessary, 2 = useful but not essential,
#' or 3 = essential. CVR = (ne - N/2) / (N/2), where ne is the number of
#' experts who rated the item "essential" and N is the number of experts.
#'
#' @inheritParams cvi
#' @param alpha Significance level for the critical value (default 0.05).
#' @inherit cvi return
#' @references
#' Lawshe CH (1975). A quantitative approach to content validity. Personnel
#' Psychology, 28(4), 563-575. \doi{10.1111/j.1744-6570.1975.tb01393.x}
#'
#' Ayre C, Scally AJ (2014). Critical values for Lawshe's content validity
#' ratio: revisiting the original methods of calculation. Measurement and
#' Evaluation in Counseling and Development, 47(1), 79-86.
#' \doi{10.1177/0748175613513808}
#' @examples
#' res <- cvr(cvr_example)
#' res
#' plot(res)
#' @export
cvr <- function(data, alpha = 0.05, items_in = "rows", sheet = NULL) {
  p <- .prepare(data, "cvr", items_in, sheet)
  m <- p$m; N <- ncol(m); K <- nrow(m)
  ne <- rowSums(m == 3)
  value <- (ne - N / 2) / (N / 2)
  crit <- cvr_critical(N, alpha)
  dec <- ifelse(value <= 0, "Eliminate",
                ifelse(!is.na(crit$ne_critical) & ne >= crit$ne_critical, "Retain", "Revise"))
  items <- data.frame(Item = p$labels, Essential = ne, N = N, CVR = value,
                      Decision = dec, stringsAsFactors = FALSE)
  kept <- items$CVR[items$Decision == "Retain"]
  res <- list(type = "cvr", items = items, ratings = m, N = N, K = K,
              alpha = alpha, critical = crit,
              summary = list(mean_cvr = mean(value),
                             lawshe_cvi = if (length(kept)) mean(kept) else NA_real_,
                             retained = sum(dec == "Retain"),
                             revise = sum(dec == "Revise"),
                             eliminate = sum(dec == "Eliminate")),
              rater_prop = colMeans(m == 3))
  class(res) <- "validity_index"
  res
}

# shared engine for CVI and FVI
.agree_index <- function(p, type, cutoff) {
  m <- p$m; N <- ncol(m); K <- nrow(m)
  if (identical(cutoff, "auto")) {
    cut <- if (type == "cvi") cvi_cutoff(N) else 0.83
    cut_note <- if (type == "cvi") paste0("automatic for ", N, " experts") else "default"
  } else {
    cut <- as.numeric(cutoff)
    if (is.na(cut) || cut <= 0 || cut > 1) stop("`cutoff` must be \"auto\" or a number between 0 and 1.", call. = FALSE)
    cut_note <- "set by user"
  }
  agree <- rowSums(m >= 3)
  value <- agree / N
  ua <- as.integer(agree == N)
  pc <- choose(N, agree) * 0.5^N
  kappa <- (value - pc) / (1 - pc)
  v2 <- round(value + 1e-9, 2)
  dec <- ifelse(!is.na(cut) & v2 >= cut, "Retain", ifelse(v2 >= 0.70, "Revise", "Eliminate"))
  items <- data.frame(Item = p$labels, Agree = agree, N = N, Index = value,
                      Pc = pc, Kappa = kappa, Kappa_rating = kappa_rating(kappa),
                      UA = ua, Decision = dec, stringsAsFactors = FALSE)
  names(items)[4] <- if (type == "cvi") "I_CVI" else "I_FVI"
  if (type == "fvi") items$Pc <- items$Kappa <- items$Kappa_rating <- NULL
  if (N < 2 && type == "cvi") warning("A CVI needs at least 2 experts; 6-10 are recommended.", call. = FALSE)
  if (N < 10 && type == "fvi") message("Note: at least 10 raters are recommended for face validity (Yusoff, 2019).")
  res <- list(type = type, items = items, ratings = m, N = N, K = K,
              cutoff = cut, cutoff_note = cut_note,
              summary = list(ave = mean(value), ua = mean(ua),
                             ave_by_rater = mean(colMeans(m >= 3)),
                             retained = sum(dec == "Retain"),
                             revise = sum(dec == "Revise"),
                             eliminate = sum(dec == "Eliminate"),
                             kappa_excellent = if (type == "cvi") sum(kappa > 0.74) else NA),
              rater_prop = colMeans(m >= 3))
  class(res) <- "validity_index"
  res
}

#' Acceptable I-CVI for a given number of experts
#'
#' 2 experts: 0.80 (Davis, 1992); 3-5 experts: 1.00 (Polit and Beck, 2006);
#' 6-8 experts: 0.83 (Lynn, 1986); 9 or more: 0.78 (Lynn, 1986; Polit et al., 2007).
#' @param n Number of experts.
#' @return The minimum acceptable I-CVI (NA for fewer than 2 experts).
#' @examples
#' cvi_cutoff(c(2, 5, 6, 10))
#' @export
cvi_cutoff <- function(n) {
  vapply(n, function(k) {
    if (k < 2) NA_real_ else if (k == 2) 0.80 else if (k <= 5) 1 else if (k <= 8) 0.83 else 0.78
  }, numeric(1))
}

#' Critical values for Lawshe's CVR
#'
#' Exact one-tailed binomial critical values (Ayre and Scally, 2014): the
#' smallest number of "essential" ratings whose probability under chance
#' (p = 0.5) is at most `alpha`.
#' @param n Number of experts (one or more values).
#' @param alpha Significance level (default 0.05).
#' @return A data frame with the panel size, the minimum number of
#'   "essential" ratings, the critical CVR and its exact p-value.
#' @examples
#' cvr_critical(5:15)
#' @export
cvr_critical <- function(n, alpha = 0.05) {
  rows <- lapply(n, function(N) {
    ne <- NA_integer_; p <- NA_real_
    if (N >= 1) for (k in seq(floor(N / 2) + 1, N)) {
      pk <- stats::pbinom(k - 1, N, 0.5, lower.tail = FALSE)
      if (pk <= alpha + 1e-12) { ne <- k; p <- pk; break }
    }
    data.frame(N = N, ne_critical = ne,
               cvr_critical = if (is.na(ne)) NA_real_ else (ne - N / 2) / (N / 2),
               p_value = p)
  })
  do.call(rbind, rows)
}

#' Rate modified kappa values
#'
#' Labels kappa as Excellent (> 0.74), Good (0.60-0.74), Fair (0.40-0.59)
#' or Poor (< 0.40), following Cicchetti and Sparrow (1981) as used by
#' Polit, Beck and Owen (2007).
#' @param kappa Numeric vector of kappa values.
#' @return Character vector.
#' @examples
#' kappa_rating(c(0.9, 0.65, 0.5, 0.2))
#' @export
kappa_rating <- function(kappa) {
  ifelse(kappa > 0.74, "Excellent", ifelse(kappa >= 0.60, "Good",
         ifelse(kappa >= 0.40, "Fair", "Poor")))
}

#' Analyse every sheet of a template workbook at once
#'
#' Opens an Excel workbook (for example the all-in-one template) and runs
#' [cvi()], [fvi()] and/or [cvr()] on every sheet named CVI, FVI or CVR that
#' contains ratings.
#' @param file Path to the `.xlsx` workbook.
#' @return A named list of results (`cvi`, `fvi`, `cvr`), one for each sheet found.
#' @examples
#' if (requireNamespace("writexl", quietly = TRUE)) {
#'   f <- tempfile(fileext = ".xlsx")
#'   writexl::write_xlsx(list(CVI = cvi_example, CVR = cvr_example), f)
#'   all <- validity_all(f)
#'   all$cvi
#'   plot(all$cvr)
#' }
#' @export
validity_all <- function(file) {
  sheets <- readxl::excel_sheets(file)
  out <- list()
  for (t in c("cvi", "fvi", "cvr")) {
    s <- sheets[tolower(sheets) == t]
    if (!length(s)) next
    raw <- suppressMessages(readxl::read_excel(file, sheet = s[1], col_names = FALSE, col_types = "text"))
    if (is.null(.clean_raw(raw))) next
    out[[t]] <- switch(t, cvi = cvi(file, sheet = s[1]), fvi = fvi(file, sheet = s[1]),
                       cvr = cvr(file, sheet = s[1]))
  }
  if (!length(out)) stop("No sheet named CVI, FVI or CVR with ratings was found.", call. = FALSE)
  message("Analysed: ", paste(toupper(names(out)), collapse = ", "))
  out
}

#' @export
as.data.frame.validity_index <- function(x, ...) x$items
