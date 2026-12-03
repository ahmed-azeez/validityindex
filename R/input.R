# Reading and checking rating data ------------------------------------------

#' Read ratings from an Excel or CSV file
#'
#' Reads a ratings table laid out with one row per item and one column per
#' rater (the first column holds the item labels). Rows whose first cell
#' starts with `#` and completely empty rows or columns are ignored, so the
#' templates made by [validity_template()] and by the online calculator can be
#' read directly.
#'
#' @param file Path to an `.xlsx`, `.xls` or `.csv` file.
#' @param sheet For Excel files, the sheet name or number. If `NULL`, a sheet
#'   named after `type` (e.g. "CVI") is used when it exists, otherwise the
#'   first sheet that contains data.
#' @param type Optional: "cvi", "fvi" or "cvr", used only to choose a sheet.
#' @return A data frame: first column `Item`, then one column per rater.
#' @examples
#' f <- tempfile(fileext = ".csv")
#' write.csv(cvi_example, f, row.names = FALSE)
#' read_ratings(f)
#' @export
read_ratings <- function(file, sheet = NULL, type = NULL) {
  if (!is.character(file) || length(file) != 1L || !file.exists(file)) {
    stop("File not found: ", file,
         "\nTip: use file.choose() to pick the file, e.g. cvi(file.choose())",
         call. = FALSE)
  }
  ext <- tolower(tools::file_ext(file))
  if (ext == "csv") {
    raw <- utils::read.csv(file, header = FALSE, colClasses = "character",
                           na.strings = c("", "NA"), check.names = FALSE,
                           fileEncoding = "UTF-8-BOM", strip.white = TRUE)
  } else if (ext %in% c("xlsx", "xls")) {
    sheets <- readxl::excel_sheets(file)
    if (is.null(sheet)) {
      hit <- if (!is.null(type)) which(tolower(sheets) == tolower(type)) else integer(0)
      if (length(hit)) {
        sheet <- sheets[hit[1]]
      } else {
        sheet <- NULL
        for (s in sheets) {
          tmp <- suppressMessages(readxl::read_excel(file, sheet = s, col_names = FALSE,
                                                     col_types = "text"))
          if (!is.null(.clean_raw(tmp))) { sheet <- s; break }
        }
        if (is.null(sheet)) stop("No sheet in this file contains a ratings table.", call. = FALSE)
      }
    }
    raw <- suppressMessages(readxl::read_excel(file, sheet = sheet, col_names = FALSE,
                                               col_types = "text"))
  } else {
    stop("Please use an .xlsx, .xls or .csv file.", call. = FALSE)
  }
  out <- .clean_raw(raw)
  if (is.null(out)) stop("No ratings table found in ", basename(file), call. = FALSE)
  out
}

# Turn a raw (all-text) table into Item + rater columns; NULL if nothing usable
.clean_raw <- function(raw) {
  raw <- as.data.frame(raw, stringsAsFactors = FALSE)
  if (!nrow(raw) || !ncol(raw)) return(NULL)
  raw[] <- lapply(raw, function(x) { x <- trimws(as.character(x)); x[x == ""] <- NA; x })
  first <- raw[[1]]
  keep <- !(grepl("^#", first) %in% TRUE) & rowSums(!is.na(raw)) > 0
  raw <- raw[keep, , drop = FALSE]
  if (nrow(raw) < 2) return(NULL)
  header <- unlist(raw[1, ], use.names = FALSE)
  body <- raw[-1, , drop = FALSE]
  used <- !is.na(header) | colSums(!is.na(body)) > 0
  used[1] <- TRUE
  body <- body[, used, drop = FALSE]
  header <- header[used]
  if (ncol(body) < 2) return(NULL)
  # only keep sheets that actually hold at least one rating
  if (all(is.na(body[, -1]))) return(NULL)
  header[is.na(header)] <- paste0("Rater_", seq_along(header))[is.na(header)]
  header[1] <- "Item"
  names(body) <- make.unique(header)
  rownames(body) <- NULL
  body
}

# Split user input into labels + numeric rating matrix ----------------------
.prepare <- function(data, type, items_in = "rows", sheet = NULL) {
  if (is.character(data) && length(data) == 1L) {
    data <- read_ratings(data, sheet = sheet, type = type)
  }
  if (is.matrix(data)) data <- as.data.frame(data, stringsAsFactors = FALSE)
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame, a matrix, or the path to an Excel/CSV file.",
         call. = FALSE)
  }
  items_in <- match.arg(items_in, c("rows", "columns"))
  numlike <- function(x) {
    x <- as.character(x); x <- x[!is.na(x) & trimws(x) != ""]
    length(x) == 0 || !anyNA(suppressWarnings(as.numeric(x)))
  }
  has_label <- ncol(data) > 1 && !numlike(data[[1]])
  if (items_in == "columns") {
    # one row per rater, one column per item
    if (has_label) data <- data[, -1, drop = FALSE]
    labels <- names(data)
    m <- t(sapply(data, function(x) suppressWarnings(as.numeric(as.character(x)))))
    if (ncol(data) == 1) m <- matrix(m, nrow = 1)
    raters <- paste0("Rater_", seq_len(ncol(m)))
  } else {
    if (has_label) {
      labels <- as.character(data[[1]])
      data <- data[, -1, drop = FALSE]
    } else {
      rn <- rownames(data)
      labels <- if (!is.null(rn) && !identical(rn, as.character(seq_len(nrow(data))))) rn else
        paste("Item", seq_len(nrow(data)))
    }
    raw_txt <- lapply(data, as.character)
    m <- sapply(data, function(x) suppressWarnings(as.numeric(as.character(x))))
    if (is.null(dim(m))) m <- matrix(m, nrow = nrow(data))
    bad_txt <- mapply(function(txt, num) !is.na(txt) & trimws(txt) != "" & is.na(num),
                      raw_txt, as.data.frame(m))
    if (is.null(dim(bad_txt))) bad_txt <- matrix(bad_txt, nrow = nrow(data))
    if (any(bad_txt)) {
      w <- which(bad_txt, arr.ind = TRUE)[1, ]
      stop("Non-numeric rating found: item '", labels[w[1]], "', column '",
           names(data)[w[2]], "'.", call. = FALSE)
    }
    raters <- names(data)
  }
  labels[is.na(labels) | labels == ""] <- paste("Item", which(is.na(labels) | labels == ""))
  m <- matrix(as.numeric(m), nrow = length(labels))
  # drop raters (columns) and items (rows) that are completely empty
  keep_c <- colSums(!is.na(m)) > 0
  keep_r <- rowSums(!is.na(m)) > 0
  if (any(!keep_r)) message("Ignoring ", sum(!keep_r), " empty item row(s).")
  m <- m[keep_r, keep_c, drop = FALSE]
  labels <- labels[keep_r]
  raters <- if (length(raters) == length(keep_c)) raters[keep_c] else paste0("Rater_", seq_len(ncol(m)))
  if (!length(m)) stop("No ratings found.", call. = FALSE)
  dimnames(m) <- list(labels, raters)

  maxv <- if (type == "cvr") 3 else 4
  if (anyNA(m)) {
    w <- which(is.na(m), arr.ind = TRUE)
    where <- paste0("'", labels[w[, 1]], "' (", raters[w[, 2]], ")")
    stop(sum(is.na(m)), " missing rating(s), e.g. ", paste(utils::head(where, 5), collapse = ", "),
         ".\nEvery rater must rate every item.", call. = FALSE)
  }
  if (any(m != round(m) | m < 1 | m > maxv)) {
    w <- which(m != round(m) | m < 1 | m > maxv, arr.ind = TRUE)[1, ]
    stop("Ratings must be whole numbers from 1 to ", maxv, " for ", toupper(type),
         ". Found ", m[w[1], w[2]], " for item '", labels[w[1]], "' (", raters[w[2]], ").",
         if (type == "cvr") "\nCVR uses: 1 = not necessary, 2 = useful but not essential, 3 = essential." else "",
         call. = FALSE)
  }
  list(m = m, labels = labels, raters = raters)
}
