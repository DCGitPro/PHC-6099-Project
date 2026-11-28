##' One-way ANOVA from scratch
##'
##' Splits numeric values into groups and runs a one-way ANOVA, returning the F statistic, p-value, and sums of squares.
##' @param values numeric vector of outcome values
##' @param groups vector showing which group each value belongs to
##' @return named vector: p, F, df_between, df_within, SSB, SSW
##' @author Jack Arnold
##' @import stats
##' @export
##' @examples
##' ArnoldOVA(iris$Sepal.Length, iris$Species)
ArnoldOVA <- function (values, groups) {

  if (!is.numeric(values))
    stop("Your values must be numeric")

  if (length(unique(groups)) < 2)
    stop("groups must have at least 2 categories")

  if (anyNA(values))
    stop("Values cannot contain missing values")

  if (anyNA(groups))
    stop("Some value(s) are missing a group. Groups cannot contain missing values")

  if (length(values) != length(groups))
    stop("The values must have equal entries across groups")

  count <- table(groups)
  if (min(count) < 3)
    stop("Each group must contain at least 3 values")

  groupmean <- tapply(values, groups, mean)
  allmean <- mean(values)
  k <- length(groupmean)
  N <- length(values)

  #SSB
  SSB <- sum(count * (groupmean - allmean)^2)

  #SSW
  vari <- tapply(values, groups, var)
  SSW <- sum((count - 1) * vari)

  #For the F_statistic
  MSB <- SSB/(k - 1)
  MSW <- SSW/(N - k)
  Fstat <- MSB/MSW

  #For the p-value
  p_val <- pf(Fstat, k - 1, N - k, lower.tail = FALSE)

  # Assumptions
  # 1. Groups should be normal (Shapiro-Wilk p-value per group should be > 0.05)
  p <- tapply(values, groups, function(x) shapiro.test(x)$p.value)
  if (any(p < 0.05)) warning("Data is not normal")

  # 2. Equal variance: largest SD should be less than twice the smallest
  SD <- tapply(values, groups, sd)
  if (max(SD) - 2*min(SD) > 0) warning("Variance is not equal across groups")

  # 3. Groups must be independent (study design, cannot be tested here)

  #Output
  c(p = p_val, F = Fstat, df_between = k - 1, df_within = N - k, SSB = SSB, SSW = SSW)
}
