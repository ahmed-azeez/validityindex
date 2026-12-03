# Reporting text and exports ----------------------------------------------

#' Ready-to-use Methods and Results text
#'
#' Writes a Methods and a Results paragraph for your manuscript from the
#' result of [cvi()], [fvi()] or [cvr()]. Edit the wording to fit your study;
#' text in square brackets must be completed by you.
#' @param x A result from [cvi()], [fvi()] or [cvr()].
#' @param print Show the text in the console (default `TRUE`).
#' @return The text, invisibly.
#' @examples
#' report(cvi(cvi_example))
#' @export
report <- function(x, print = TRUE) {
  stopifnot(inherits(x, "validity_index"))
  it <- x$items; s <- x$summary; N <- x$N; K <- x$K
  flag <- it$Item[it$Decision != "Retain"]
  fl <- if (length(flag)) paste0(" The following ", if (length(flag) > 1) "items fell" else "item fell",
                                 " below the criterion and ", if (length(flag) > 1) "were" else "was",
                                 " [revised/removed]: ", paste(flag, collapse = ", "), ".") else ""
  pkg <- "the cvi R package (Azeez, 2026)"
  rng <- function(v) paste0(.f2(min(v)), " to ", .f2(max(v)))
  txt <- switch(x$type,
    cvi = c(
      paste0("Methods: Content validity was evaluated by a panel of ", N, " experts, who independently rated the relevance of each of the ", K,
             " items on a 4-point scale (1 = not relevant, 2 = somewhat relevant, 3 = quite relevant, 4 = highly relevant). Ratings of 3 or 4 were recoded as 1 and ratings of 1 or 2 as 0. The item-level content validity index (I-CVI) and the scale-level indices based on the averaging method (S-CVI/Ave) and the universal agreement method (S-CVI/UA) were calculated following Yusoff (2019), and a modified kappa statistic was computed for each item to adjust for chance agreement (Polit et al., 2007). Items were considered acceptable when I-CVI >= ",
             .f2(x$cutoff), " for a panel of ", N, " experts; S-CVI/Ave >= 0.90 and S-CVI/UA >= 0.80 indicated acceptable scale-level content validity (Polit & Beck, 2006). Analyses were performed with ", pkg, "."),
      paste0("Results: I-CVI values ranged from ", rng(it$I_CVI), ", and ", s$retained, " of ", K, " items met the acceptance criterion.", fl,
             " Modified kappa values ranged from ", rng(it$Kappa), ", with ", s$kappa_excellent, " items rated excellent (kappa > 0.74). The S-CVI/Ave was ",
             .f2(s$ave), " and the S-CVI/UA was ", .f2(s$ua), ".")),
    fvi = c(
      paste0("Methods: Response process (face) validity was evaluated by ", N, " raters from the target population, who independently rated the clarity and comprehension of each of the ", K,
             " items on a 4-point scale (1 = not clear and understandable to 4 = highly clear and understandable). Ratings of 3 or 4 were recoded as 1 and ratings of 1 or 2 as 0. The item-level face validity index (I-FVI) and the scale-level indices based on the averaging (S-FVI/Ave) and universal agreement (S-FVI/UA) methods were calculated following Yusoff (2019). An I-FVI >= ",
             .f2(x$cutoff), " was considered acceptable. Analyses were performed with ", pkg, "."),
      paste0("Results: I-FVI values ranged from ", rng(it$I_FVI), ", and ", s$retained, " of ", K, " items met the acceptance criterion.", fl,
             " The S-FVI/Ave was ", .f2(s$ave), " and the S-FVI/UA was ", .f2(s$ua), ".")),
    cvr = {
      cr <- x$critical
      c(paste0("Methods: Content validity was assessed using Lawshe's (1975) content validity ratio. A panel of ", N, " experts rated each of the ", K,
               " items as essential, useful but not essential, or not necessary. The CVR was calculated for each item as CVR = (ne - N/2)/(N/2), where ne is the number of experts rating the item essential. Items were retained when the CVR reached the critical value derived from the exact one-tailed binomial distribution at alpha = ",
               x$alpha, " (Ayre & Scally, 2014)",
               if (!is.na(cr$ne_critical)) paste0(", which for ", N, " experts corresponds to ne >= ", cr$ne_critical, " (CVR >= ", .f3(cr$cvr_critical), ")") else "",
               ". Analyses were performed with ", pkg, "."),
        paste0("Results: Item CVR values ranged from ", rng(it$CVR), " (mean ", .f2(s$mean_cvr), "). ", s$retained, " of ", K,
               " items reached the critical value and were retained.", fl,
               if (!is.na(s$lawshe_cvi)) paste0(" The content validity index of the retained items (mean CVR) was ", .f2(s$lawshe_cvi), ".") else ""))
    })
  if (print) { cat("\n"); for (p in txt) cat(strwrap(p, width = 80), "", sep = "\n") }
  invisible(paste(txt, collapse = "\n\n"))
}

#' Save results to Excel (or CSV)
#'
#' Saves the item table, the scale-level summary and the raw ratings. With an
#' `.xlsx` file name the three tables become three sheets (this needs the
#' writexl package, installed automatically on first use if you agree);
#' with a `.csv` name only the item table is saved.
#' @param x A result from [cvi()], [fvi()] or [cvr()], or a list of results
#'   from [validity_all()].
#' @param file File name, e.g. `"cvi_results.xlsx"`. The file is saved in
#'   your working folder (see `getwd()`) unless you give a full path.
#' @return The file path, invisibly.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' save_results(cvi(cvi_example), f)
#' @export
save_results <- function(x, file) {
  if (missing(file)) stop("Please give a file name, e.g. save_results(result, \"cvi_results.xlsx\")", call. = FALSE)
  res <- if (inherits(x, "validity_index")) list(x) else x
  if (tolower(tools::file_ext(file)) == "csv") {
    utils::write.csv(res[[1]]$items, file, row.names = FALSE)
  } else {
    if (!requireNamespace("writexl", quietly = TRUE)) {
      stop("Saving to Excel needs the 'writexl' package. Run install.packages(\"writexl\") once, then try again,\n",
           "or save as CSV instead: save_results(result, \"results.csv\")", call. = FALSE)
    }
    sheets <- list()
    for (r in res) {
      t <- toupper(r$type)
      sm <- summary(r)
      sm <- rbind(data.frame(Measure = c("raters_N", "items_K", if (r$type == "cvr") "critical_CVR" else "cutoff"),
                             Value = c(r$N, r$K, if (r$type == "cvr") round(r$critical$cvr_critical, 3) else r$cutoff)), sm)
      items <- r$items
      num <- vapply(items, is.numeric, logical(1))
      items[num] <- lapply(items[num], function(v) round(v, 3))
      raw <- data.frame(Item = rownames(r$ratings), r$ratings, check.names = FALSE, row.names = NULL)
      sheets[[paste(t, "summary")]] <- sm
      sheets[[paste(t, "items")]] <- items
      sheets[[paste(t, "ratings")]] <- raw
    }
    writexl::write_xlsx(sheets, file)
  }
  message("Saved: ", normalizePath(file, mustWork = FALSE))
  invisible(file)
}

#' Save all four charts as image files
#'
#' @param x A result from [cvi()], [fvi()] or [cvr()].
#' @param folder Folder to save into, e.g. `"my_charts"` (created if needed).
#' @param format `"png"` (default), `"pdf"`, `"tiff"` or `"svg"`.
#' @param dpi Resolution for png/tiff (default 300, suitable for journals).
#' @return The file paths, invisibly.
#' @examples
#' save_plots(cvi(cvi_example), folder = tempdir())
#' @export
save_plots <- function(x, folder, format = "png", dpi = 300) {
  if (missing(folder)) stop("Please give a folder name, e.g. save_plots(result, \"my_charts\")", call. = FALSE)
  stopifnot(inherits(x, "validity_index"))
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  sizes <- list(items = c(7, 1.6 + 0.28 * x$K), donut = c(7, 4.5), raters = c(7, 4.5),
                distribution = c(7, 1.9 + 0.28 * x$K))
  files <- character(0)
  for (t in names(sizes)) {
    f <- file.path(folder, paste0(x$type, "_", t, ".", format))
    ggplot2::ggsave(f, plot.validity_index(x, t), width = sizes[[t]][1], height = sizes[[t]][2],
                    dpi = dpi, bg = "white")
    files <- c(files, f)
  }
  message("Saved ", length(files), " charts in ", normalizePath(folder))
  invisible(files)
}

#' Make a blank data-entry template
#'
#' Creates an Excel (or CSV) file with one row per item and one column per
#' rater, ready to fill in. `type = "all"` makes one workbook with an
#' Instructions sheet and separate CVI, FVI and CVR sheets.
#' @param file File name, e.g. `"my_template.xlsx"` (or `.csv` for a single index).
#' @param type `"all"` (default), `"cvi"`, `"fvi"` or `"cvr"`.
#' @param raters Number of rater columns (default 10).
#' @param items Number of item rows (default 10).
#' @return The file path, invisibly.
#' @examples
#' validity_template(tempfile(fileext = ".csv"), type = "cvr")
#' @export
validity_template <- function(file, type = c("all", "cvi", "fvi", "cvr"), raters = 10, items = 10) {
  if (missing(file)) stop("Please give a file name, e.g. validity_template(\"my_template.xlsx\")", call. = FALSE)
  type <- match.arg(type)
  make <- function(t) {
    d <- data.frame(Item = paste("Item", seq_len(items)), matrix(NA_real_, items, raters))
    names(d)[-1] <- paste0(if (t == "fvi") "Rater_" else "Expert_", seq_len(raters))
    d
  }
  if (tolower(tools::file_ext(file)) == "csv") {
    if (type == "all") stop("type = \"all\" needs an .xlsx file name.", call. = FALSE)
    utils::write.csv(make(type), file, row.names = FALSE, na = "")
  } else {
    if (!requireNamespace("writexl", quietly = TRUE)) {
      stop("Excel templates need the 'writexl' package. Run install.packages(\"writexl\") once,\n",
           "or make a CSV template: validity_template(\"cvi\", file = \"cvi_template.csv\")", call. = FALSE)
    }
    sheets <- list()
    if (type == "all") {
      sheets$Instructions <- data.frame(Instructions = c(
        "Fill in the sheet(s) you need. Leave the others empty.",
        "One row per item (column A = item label); one column per rater. Add or delete columns/rows as needed.",
        "CVI: relevance 1 = not relevant, 2 = somewhat relevant, 3 = quite relevant, 4 = highly relevant.",
        "FVI: clarity 1 = not clear, 2 = somewhat clear, 3 = quite clear, 4 = highly clear and understandable.",
        "CVR: necessity 1 = not necessary, 2 = useful but not essential, 3 = essential.",
        "In R: results <- validity_all(\"this_file.xlsx\")  or  cvi(\"this_file.xlsx\")"))
      for (t in c("cvi", "fvi", "cvr")) sheets[[toupper(t)]] <- make(t)
    } else sheets[[toupper(type)]] <- make(type)
    writexl::write_xlsx(sheets, file)
  }
  message("Template saved: ", normalizePath(file, mustWork = FALSE))
  invisible(file)
}
