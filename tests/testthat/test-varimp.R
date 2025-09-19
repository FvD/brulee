library(brulee)
library(recipes)
library(yardstick)

test_that("high level tests", {
  data(bivariate, package = "modeldata")

  set.seed(20)
  nn_log_biv <- brulee_mlp(
    Class ~ log(A) + log(B),
    data = bivariate_train,
    epochs = 150,
    hidden_units = 3
  )

  expect_silent(vv <- varImp(nn_log_biv))

  expect_true(ncol(vv$importance) == length(levels(TrainClasses)))
  expect_true(nrow(vv$importance) == ncol(TrainData))
})
