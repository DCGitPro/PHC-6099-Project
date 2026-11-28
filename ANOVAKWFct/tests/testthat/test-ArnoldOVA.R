test_that("ArnoldOVA gives the same F as aov()", {
  #usethe iris data
  result <- ArnoldOVA(iris$Sepal.Length, iris$Species)

  #run the r ANOVA on the same data
  model <- aov(Sepal.Length ~ Species, data = iris)
  table <- summary(model)[[1]]

  #then the F values should match
  expect_equal(result[["F"]], table[["F value"]][1], tolerance = 1e-6)
})
