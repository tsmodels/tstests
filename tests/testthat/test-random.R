test_that("mincer", {
    set.seed(100)
    actual <- rnorm(1000)
    predicted <- rev(actual)
    test <- minzar_test(actual, predicted)
    expect_lt(test$table[3]$`Pr(>|t|)`, 0.01)

    set.seed(100)
    actual <- rnorm(1000)
    predicted <- actual + rnorm(1000, 0, 0.01)
    test <- minzar_test(actual, predicted)
    expect_equal(test$table[2]$Estimate, 1, tolerance = 0.01)
})

test_that("dac", {
    set.seed(100)
    actual <- rnorm(1000)
    predicted <- actual + rnorm(1000, 0, 0.01)
    test <- dac_test(actual, predicted)
    expect_lt(test$table[1]$`Pr(>|t|)`, 0.01)
    expect_lt(test$table[2]$`Pr(>|t|)`, 0.01)
})

test_that("signbias", {
    set.seed(100)
    x <- rnorm(1000)
    test <- signbias_test(x, sigma = 1)
    expect_gt(test$table[4]$`Pr(>|t|)`, 0.5)
})

test_that("hongli", {
    set.seed(100)
    x <- runif(500)
    n <- length(x)
    res <- hongli_test(x, lags = 2)$table[["Statistic (z)"]]
    v1 <- mean((x - mean(x))^2)
    v2 <- mean((x^2 - mean(x^2))^2)
    c11 <- sum(x[-1] * x[-n]) / n - (sum(x[-1]) / n) * (sum(x[-n]) / n)
    c12 <- sum(x[-1] * (x[-n]^2)) / n - (sum(x[-1]) / n) * (sum(x[-n]^2) / n)
    c21 <- sum((x[-1]^2) * x[-n]) / n - (sum(x[-1]^2) / n) * (sum(x[-n]) / n)
    denom_w <- sqrt(2 * 0.25^2)
    expect_equal(res[1], (0.25 * (n - 1) * (c11 / v1)^2 - 0.25) / denom_w, tolerance = 1e-12)
    expect_equal(res[5], (0.25 * (n - 1) * (c12 / sqrt(v1 * v2))^2 - 0.25) / denom_w, tolerance = 1e-12)
    expect_equal(res[6], (0.25 * (n - 1) * (c21 / sqrt(v2 * v1))^2 - 0.25) / denom_w, tolerance = 1e-12)

    set.seed(1)
    m_stats <- t(replicate(100, hongli_test(runif(1000), lags = 4)$table[["Statistic (z)"]][1:6]))
    expect_true(all(apply(m_stats, 2, sd) < 1.3))
    expect_true(all(colMeans(m_stats > qnorm(0.95)) <= 0.10))
})



