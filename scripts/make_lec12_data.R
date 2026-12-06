# Build the datasets that lec12 (ANOVA) mentions, so the slide numbers are stable
# instead of changing every render.
#
# Usage (from the repo root):
#   Rscript scripts/make_lec12_data.R
#
# Writes five CSVs to lec12/data/:
#   coffee_happiness.csv   3 groups x 30, happiness 1-10 (whole numbers), means exactly 8 / 6 / 5
#   coffee_variance.csv    3 groups x 30, means 7.5 / 5 / 5 and SDs 1 / 1 / 2 (the variance picture)
#   ssld_iq.csv            3 groups x 100, IQ, matches the "Reporting F" slide: M and SD per group,
#                          F(2, 297) = 1.98, p = .14
#   tiny_happiness.csv     3 groups x 3, typed by hand for the by-hand SS example
#                          (SS_B = 24, SS_E = 12, F = 6)
#   practice_study_methods.csv  3 groups x 15, exam scores for the practice problem
#                          (means 73 / 71 / 82, SD 8)

library(dplyr)
library(tibble)
library(readr)

# Scores with an exact mean and SD: rescale a random draw.
exact <- function(n, mean, sd) {
  mean + sd * as.numeric(scale(x = rnorm(n = n)))
}

# Whole-number scores on 1-10 with an exact mean: draw, round, then nudge random
# scores by 1 until the total matches n * mean.
integer_scores <- function(n, mean, sd, lo = 1, hi = 10) {
  x <- round(x = pmin(pmax(rnorm(n = n, mean = mean, sd = sd), lo), hi))
  target <- round(x = n * mean)
  while (sum(x) != target) {
    step <- sign(x = target - sum(x))
    movable <- which(x + step >= lo & x + step <= hi)
    i <- sample(x = movable, size = 1)
    x[i] <- x[i] + step
  }
  x
}

# 1. Coffee Vol. 2: happiness by condition ---------------------------------
set.seed(seed = 1201)
coffee_happiness <- tibble(
  condition = factor(x = rep(x = c("Coffee", "Placebo", "Control"), each = 30),
                     levels = c("Coffee", "Placebo", "Control")),
  happiness = c(integer_scores(n = 30, mean = 8, sd = 1),
                integer_scores(n = 30, mean = 6, sd = 1),
                integer_scores(n = 30, mean = 5, sd = 1))
)

# 2. Between-subjects picture: same means, different spreads ------------------
set.seed(seed = 1202)
coffee_variance <- tibble(
  condition = factor(x = rep(x = c("Coffee", "Placebo", "Control"), each = 30),
                     levels = c("Coffee", "Placebo", "Control")),
  score = round(x = c(exact(n = 30, mean = 7.5, sd = 1),
                      exact(n = 30, mean = 5,   sd = 1),
                      exact(n = 30, mean = 5,   sd = 2)), digits = 2)
)

# 3. Super Secret Limitless Drug: IQ ----------------------------------------
set.seed(seed = 1203)
ssld_iq <- tibble(
  drug = factor(x = rep(x = c("SSLD", "Placebo", "Nothing"), each = 100),
                levels = c("SSLD", "Placebo", "Nothing")),
  iq = round(x = c(exact(n = 100, mean = 118.43, sd = 15.2),
                   exact(n = 100, mean = 116.12, sd = 14.8),
                   exact(n = 100, mean = 114.20, sd = 15.1)), digits = 2)
)

# 4. By-hand example: small enough to compute SS on a slide ------------------
tiny_happiness <- tibble(
  condition = factor(x = rep(x = c("Coffee", "Placebo", "Control"), each = 3),
                     levels = c("Coffee", "Placebo", "Control")),
  happiness = c(7, 8, 9,
                4, 6, 8,
                3, 4, 5)
)

# 5. Practice problem: study methods and exam performance ---------------------
set.seed(seed = 1204)
practice_study_methods <- tibble(
  method = factor(x = rep(x = c("Flashcards", "Rereading", "PracticeTesting"), each = 15),
                  levels = c("Flashcards", "Rereading", "PracticeTesting")),
  exam_score = round(x = c(exact(n = 15, mean = 73, sd = 8),
                           exact(n = 15, mean = 71, sd = 8),
                           exact(n = 15, mean = 82, sd = 8)), digits = 1)
)

dir.create(path = "lec12/data", showWarnings = FALSE)
write_csv(x = coffee_happiness, file = "lec12/data/coffee_happiness.csv")
write_csv(x = coffee_variance,  file = "lec12/data/coffee_variance.csv")
write_csv(x = ssld_iq,          file = "lec12/data/ssld_iq.csv")
write_csv(x = tiny_happiness,   file = "lec12/data/tiny_happiness.csv")
write_csv(x = practice_study_methods, file = "lec12/data/practice_study_methods.csv")

# Check each file against what the deck says --------------------------------
describe <- function(d, y, g) {
  d |>
    group_by(.data[[g]]) |>
    summarise(n = n(), M = mean(.data[[y]]), SD = sd(.data[[y]]), .groups = "drop")
}
for (spec in list(list(coffee_happiness, "happiness", "condition"),
                  list(coffee_variance,  "score",     "condition"),
                  list(ssld_iq,          "iq",        "drug"),
                  list(tiny_happiness,   "happiness", "condition"),
                  list(practice_study_methods, "exam_score", "method"))) {
  d <- spec[[1]]; y <- spec[[2]]; g <- spec[[3]]
  print(describe(d = d, y = y, g = g))
  print(summary(object = aov(formula = as.formula(paste(y, "~", g)), data = d)))
}
