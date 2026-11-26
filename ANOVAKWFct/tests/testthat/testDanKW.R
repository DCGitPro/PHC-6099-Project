test_that("test if DanKW function is correct", {
  result <- DanKW(iris, "Sepal.Length", "Species", 0.05)
  
  expect_equal(
              result$p,
              0.000000000000000000000891873433246195,
              tolerance = 1e-6
              )
  
  expect_equal(
              result$H,
              96.9374360006483,
              tolerance = 1e-6
              )
  
  expect_equal(
              result$"Displayed p-value",
              "<0.001"
              )
  
  expect_equal(
              result$df,
              2
              )
  
  
  expect_equal(
              result$alpha,
              0.05
              )
  
  
  expect_equal(
              result$"Hypothesis Testing",
              "Reject null - significant difference between groups"
              )
  
  expect_equal(
              result$N,
              150
              )
  
  expect_equal(
              result$k,
              3
              )
  
  expect_equal(
              as.vector(result$"Group Sizes"),
              c(50,50,50)
              )
  
  expect_equal(
              names(result$"Group Sizes"),
              c("setosa","versicolor","virginica")
              )
  
  expect_equal(
              as.vector(result$"Median Values"),
              c(5.0,5.9,6.5)
              )
  
  expect_equal(
              names(result$"Median Values"),
              c("setosa","versicolor","virginica")
              )
  
  expect_equal(
              as.vector(result$"Mean Ranks"),
              c(29.64,82.65,114.21)
              )
  
  expect_equal(
              names(result$"Mean Ranks"),
              c("setosa","versicolor","virginica")
              )
}
)