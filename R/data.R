#' Example CVI ratings (worked example of Yusoff, 2019)
#'
#' Relevance ratings (1-4) of 12 items by 10 experts, constructed to give the
#' same agreement pattern as the worked example in Yusoff (2019, Table 3):
#' item Q2 is rated not relevant by one expert and Q3 by all experts.
#' `cvi(cvi_example)` gives S-CVI/Ave = 0.91 and S-CVI/UA = 0.83, as in the paper.
#' @format A data frame with 12 rows and 11 columns: `Item`, then `Expert_1` to `Expert_10`.
#' @source Constructed from Yusoff MSB (2019) \doi{10.21315/eimj2019.11.2.6}.
"cvi_example"

#' Example FVI ratings (worked example of Yusoff, 2019)
#'
#' Clarity and comprehension ratings (1-4) of 12 items by 10 raters, with the
#' same agreement pattern as Yusoff (2019, Table 3): `fvi(fvi_example)` gives
#' S-FVI/Ave = 0.91 and S-FVI/UA = 0.83.
#' @format A data frame with 12 rows and 11 columns: `Item`, then `Rater_1` to `Rater_10`.
#' @source Constructed from Yusoff MSB (2019) \doi{10.21315/eimj2019.11.3.6}.
"fvi_example"

#' Example CVR ratings (illustrative)
#'
#' Necessity ratings (1 = not necessary, 2 = useful but not essential,
#' 3 = essential) of 12 items by 10 experts. Illustrative data.
#' @format A data frame with 12 rows and 11 columns: `Item`, then `Expert_1` to `Expert_10`.
"cvr_example"
