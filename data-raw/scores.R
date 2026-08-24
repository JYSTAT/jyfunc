## code to prepare `scores` dataset goes here

set.seed(2026)
scores <- data.frame(
  id
  = 1:100,
  group   = rep(c("A", "B"), each = 50),
  pretest = round(stats::rnorm(100, mean = 70, sd = 10), 1),
  posttest = round(stats::rnorm(100, mean = 75, sd = 12), 1)
)

usethis::use_data(scores, overwrite = TRUE)
