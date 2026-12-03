# cvi

[![R-CMD-check](https://github.com/ahmed-azeez/validityindex/actions/workflows/r.yml/badge.svg)](https://github.com/ahmed-azeez/validityindex/actions/workflows/r.yml)

**Easy Content Validity Index (CVI), Face Validity Index (FVI) and Content Validity Ratio (CVR) in R — with charts and ready-to-use reporting text.**

One line gives you the item table, the scale-level indices, a plain-language interpretation, four publication-quality charts, a Methods/Results paragraph and an Excel export.

Prefer not to use R? The same calculations run in your browser: **[online calculator](https://ahmed-azeez.github.io/apps/CVI-FVI-CVR-calculator.html)**.

---

## 1. Install (once)

From CRAN (once the package has been accepted there):

```r
install.packages("cvi")
```

Latest version from GitHub (works now):

```r
install.packages("remotes")
remotes::install_github("ahmed-azeez/validityindex")
```

If R asks *"Do you want to update packages?"*, type `3` (None) and press Enter. A warning that "Rtools is required" can be ignored: this package does not need it.

## 2. Use it (every time)

```r
library(cvi)

# Pick your Excel/CSV file from a window:
result <- cvi(file.choose())      # Content Validity Index
result                            # shows the table + interpretation
plot(result, "all")               # shows the four charts
report(result)                    # Methods and Results text for your paper
save_results(result, "cvi_results.xlsx")   # Excel file with all tables
save_plots(result, "my_charts")   # saves the four charts as 300-dpi PNG files
```

For the other indices, only the first word changes:

```r
result <- fvi(file.choose())      # Face Validity Index
result <- cvr(file.choose())      # Lawshe's Content Validity Ratio
```

Try it first with the built-in example data:

```r
cvi(cvi_example)
fvi(fvi_example)
cvr(cvr_example)
```

## 3. How your data should look

One row per item, one column per rater. The first column holds the item names.

| Item | Expert_1 | Expert_2 | Expert_3 | … |
|------|---------:|---------:|---------:|---|
| Q1   | 4 | 3 | 4 | … |
| Q2   | 2 | 4 | 3 | … |

| Index | Rating scale | Counted as "agree" |
|-------|--------------|--------------------|
| CVI | 1 = not relevant, 2 = somewhat relevant, 3 = quite relevant, 4 = highly relevant | 3 or 4 |
| FVI | 1 = not clear, 2 = somewhat clear, 3 = quite clear, 4 = highly clear and understandable | 3 or 4 |
| CVR | 1 = not necessary, 2 = useful but not essential, 3 = essential | 3 |

Get a blank Excel template:

```r
validity_template("my_template.xlsx")   # one workbook with CVI, FVI and CVR sheets
validity_all("my_template.xlsx")        # analyse every filled sheet at once
```

Templates downloaded from the online calculator work too.

## 4. The charts

`plot(result, "items")` — each item's index with the cut-off line  
`plot(result, "donut")` — share of items to retain, revise or eliminate  
`plot(result, "raters")` — how strict or lenient each rater was  
`plot(result, "distribution")` — how many raters chose each scale point

## 5. What is calculated

| | Item level | Scale level | Decision rule |
|---|---|---|---|
| **CVI** | I-CVI, modified kappa (κ*) | S-CVI/Ave, S-CVI/UA | I-CVI cut-off by panel size: 2 experts 0.80, 3–5 1.00, 6–8 0.83, ≥ 9 0.78; S-CVI/Ave ≥ 0.90; S-CVI/UA ≥ 0.80; κ* > 0.74 excellent |
| **FVI** | I-FVI | S-FVI/Ave, S-FVI/UA | I-FVI ≥ 0.83 (or 0.80: `fvi(data, cutoff = 0.80)`) |
| **CVR** | CVR | mean CVR, Lawshe's CVI (mean CVR of retained items) | Exact one-tailed binomial critical value, α = 0.05 |

Items below the cut-off are flagged *Revise* (index 0.70 or more) or *Eliminate* (below 0.70). For CVR: *Revise* if positive but not significant, *Eliminate* if CVR ≤ 0.

The package reproduces the worked example in Yusoff (2019): S-CVI/Ave = 0.91, S-CVI/UA = 0.83.

## References

- Yusoff MSB. ABC of content validation and content validity index calculation. *Educ Med J.* 2019;11(2):49–54. doi:10.21315/eimj2019.11.2.6
- Yusoff MSB. ABC of response process validation and face validity index calculation. *Educ Med J.* 2019;11(3):55–61. doi:10.21315/eimj2019.11.3.6
- Lynn MR. Determination and quantification of content validity. *Nurs Res.* 1986;35(6):382–5. doi:10.1097/00006199-198611000-00017
- Davis LL. Instrument review: getting the most from a panel of experts. *Appl Nurs Res.* 1992;5(4):194–7. doi:10.1016/S0897-1897(05)80008-4
- Polit DF, Beck CT. The content validity index: are you sure you know what's being reported? *Res Nurs Health.* 2006;29(5):489–97. doi:10.1002/nur.20147
- Polit DF, Beck CT, Owen SV. Is the CVI an acceptable indicator of content validity? *Res Nurs Health.* 2007;30(4):459–67. doi:10.1002/nur.20199
- Zamanzadeh V, et al. Design and implementation content validity study. *J Caring Sci.* 2015;4(2):165–78. doi:10.15171/jcs.2015.017
- Lawshe CH. A quantitative approach to content validity. *Pers Psychol.* 1975;28(4):563–75. doi:10.1111/j.1744-6570.1975.tb01393.x
- Ayre C, Scally AJ. Critical values for Lawshe's content validity ratio. *Meas Eval Couns Dev.* 2014;47(1):79–86. doi:10.1177/0748175613513808

## How to cite

```r
citation("cvi")
```
