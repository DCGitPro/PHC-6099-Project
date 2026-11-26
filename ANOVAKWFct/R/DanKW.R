##' Given two or more groups with numeric measurements in data set, we want to conduct a Kruskal-Wallis test to see if the samples come from the same distribution.
##' @title This is a nonparametric statistical test comparing the ranks of values to each other
##' @param data data set
##' @param value name of value variable in string format
##' @param group name of group variable in string format
##' @param alpha alpha level for significance testing
##' @return p-value, H statistic, degrees of freedom, alpha, hypothesis testing result, sample size, number of groups, size of each group, median value of each group, and mean ranks of each group
##' @author Daniel Chen
##' @export
##' @examples
##' DanKW(iris, 'Sepal.Length', 'Species', 0.05)

DanKW <- function(data, value, group, alpha) {

    options(scipen = 999)

    outcome <- data[[value]]
    grouping <- data[[group]]

    # Hard Stop (HS): Generate warning messages and stop calculations for input data not fulfilling necessary basic criteria for Kruskal-Wallis
    # test

    # HS1. Is the outcome data that you are comparing by groups continuous or ordinal?

    if (!is.numeric(outcome) && !is.ordered(outcome)) {
        stop("Dependent variable must be ordinal or continuous")
    }

    # HS2. Is the independent variable for the groups you are comparing categorical and contains two or more groups?

    if ((!is.factor(grouping) && !is.character(grouping)) || length(unique(grouping[!is.na(grouping)])) < 2) {
        stop("The independent variable must be categorical and have two or more categories.")
    }

    # HS3. Length of outcomes vector should be the same as that of the groups vector
    if (length(outcome) != length(grouping)) {
        stop("Outcome and grouping variables must have equal vector lengths.")
    }

    # HS4. Inputs must be atomic vectors
    if (!is.atomic(outcome) || !is.null(dim(outcome))) {
        stop("Outcome must be an atomic vector.")
    }

    if (!is.atomic(grouping) || !is.null(dim(grouping))) {
        stop("Grouping variable must be an atomic vector.")
    }

    # HS5. All observations cannot have the same value
    if (length(unique(outcome[!is.na(outcome)])) == 1) {
        stop("All observations are tied. Kruskal-Wallis test cannot be performed.")
    }



    # Kruskal-Wallis test start

    # Account for missing data
    valid <- !is.na(outcome) & !is.na(grouping)
    outcome_valid <- outcome[valid]
    group_valid <- grouping[valid]



    # HS9: Must have valid observations after excluding missing values
    if (length(outcome_valid) == 0) {
        stop("No valid observations remain after excluding missing values.")
    }



    # Drop unused levels in independent variable
    group_valid <- droplevels(as.factor(group_valid))



    # HS2a. Does the independent variable still contain at least two groups after excluding missing?

    if (length(unique(group_valid)) < 2) {
        stop("The independent variable must be categorical and have two or more categories.")
    }



    # Rank data
    ranks <- rank(outcome_valid, ties.method = "average")

    # Calculate sample size

    N = length(outcome_valid)



    # HS6. Total sample size should be at least 2
    if (N < 2) {
        stop("Total sample size must be 2 or greater.")
    }



    # Calculate size of each group
    group_size <- table(group_valid)

    # Sum ranks of each group
    sumrank_group <- tapply(ranks, group_valid, sum)

    # Calculate KW H statistic

    # Calculate the squared ranked sum divided by group size, added across all groups
    total <- sum(sumrank_group^2/group_size)

    # Multiply this sum by 12/(N(N+1))
    total2 <- total * (12/(N * (N + 1)))

    # Subtract 3(N+1) from this value
    H <- total2 - 3 * (N + 1)

    # Calculate correction factor C

    # Generate count of ranks
    rank_count <- table(ranks)

    # Filter for ranks with count>1
    tied_ranks <- rank_count[rank_count > 1]

    # Calculate C
    tied_n <- nrow(tied_ranks)

    total3 <- sum(tied_ranks^3 - tied_ranks)


    C = 1 - (total3/(N^3 - N))




    # HS7. C cannot be less than or equal to 0
    if (C <= 0) {
        stop("Correction factor is less than or equal to 0. Kruskal-Wallis test cannot be performed.")
    }




    # Calculate corrected H
    HCorr = H/C

    # Calculate the number of groups
    k <- length(sumrank_group)

    # Calculate degrees of freedom
    df <- k - 1




    # HS8. Degrees of freedom cannot be less than 1
    if (df < 1) {
        stop("Degrees of freedom is less than 1. Kruskal-Wallis test cannot be performed.")
    }




    # Calculate p-value from upper-tail of chi-squared distribution
    p_value <- stats::pchisq(HCorr, df = df, lower.tail = FALSE)



    # Assumptions: These do not stop calculations if violated, but the test results could be invalid

    # 1. Each group should have at least 5 observations - if the smallest-size group has less than 5, then assumption is violated
    if (min(group_size) < 5) {
        warning("At least one group has fewer than 5 observations. The chi-square approximation may not be accurate.")
    }

    # 2. Groups must be independent



    # Output
    if (p_value < 0.001) {
        p_display <- "<0.001"
    } else {
        p_display <- as.character(round(p_value, 3))
    }

    if (p_value < alpha) {
        test_result <- "Reject null - significant difference between groups"
    } else {
        test_result <- "Fail to reject null - nonsignificant difference between groups"
    }

    all_stats <- list(p = p_value, `Displayed p-value` = p_display, H = HCorr, df = df, alpha = alpha, `Hypothesis Testing` = test_result, N = N, k = k,
        `Group Sizes` = group_size, `Median Values` = tapply(outcome_valid, group_valid, stats::median), `Mean Ranks` = tapply(ranks, group_valid, mean))

    print(all_stats)
}
