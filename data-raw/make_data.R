# Builds the example datasets in data/
N <- 10
mk <- function(prefix) {
  m <- t(sapply(0:11, function(i) {
    r <- ifelse(((i + 0:(N - 1)) %% 3) == 0, 3, 4)
    if (i == 1) r[2] <- 2
    if (i == 2) r <- ifelse((0:(N - 1)) %% 2 == 1, 1, 2)
    r
  }))
  d <- data.frame(Item = paste0("Q", 1:12), m)
  names(d)[-1] <- paste0(prefix, 1:N)
  d
}
cvi_example <- mk("Expert_")
fvi_example <- mk("Rater_")
ne <- c(10, 9, 9, 8, 7, 6, 5, 4, 10, 9, 3, 8)
m <- t(sapply(ne, function(k) sapply(0:(N - 1), function(j) if (j < k) 3 else if (j %% 2) 2 else 1)))
cvr_example <- data.frame(Item = paste0("Q", 1:12), m)
names(cvr_example)[-1] <- paste0("Expert_", 1:N)
dir.create("data", showWarnings = FALSE)
save(cvi_example, file = "data/cvi_example.rda", compress = "bzip2")
save(fvi_example, file = "data/fvi_example.rda", compress = "bzip2")
save(cvr_example, file = "data/cvr_example.rda", compress = "bzip2")
