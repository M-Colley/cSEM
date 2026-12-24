## reverseSign() ---------------------------------------------------------------
test_that("reverseSign() returns all estimates if no sign differs", {
  expect_equal(cSEM:::reverseSign(res_single_linear, summarize(res_single_linear)),
               cSEM:::selectAndVectorize(res_single_linear))
  expect_equal(cSEM:::reverseSign(res_single_2ndorder, summarize(res_single_2ndorder)),
               cSEM:::selectAndVectorize(res_single_2ndorder))
})

test_that("reverseSign() flips only parameters whose sign differs", {
  x_ref <- cSEM:::selectAndVectorize(res_single_linear)
  s     <- summarize(res_single_linear)
  s$Estimates$Path_estimates$Estimate[1]   <- -s$Estimates$Path_estimates$Estimate[1]
  s$Estimates$Weight_estimates$Estimate[1] <- -s$Estimates$Weight_estimates$Estimate[1]
  out <- cSEM:::reverseSign(res_single_linear, s)
  
  expect_equal(out$Path_estimates[1], -x_ref$Path_estimates[1])
  expect_equal(out$Path_estimates[-1], x_ref$Path_estimates[-1])
  expect_equal(out$Weight_estimates[1], -x_ref$Weight_estimates[1])
  expect_equal(out$Weight_estimates[-1], x_ref$Weight_estimates[-1])
  # Effects must not follow the weight flip
  expect_equal(out$Total_effect, x_ref$Total_effect)
  expect_equal(out$Indirect_effect, x_ref$Indirect_effect)
})

## resampleData() -------------------------------------------------------------
test_that("resampleData() ignores a user object called data_split", {
  assign("data_split", list(train = iris[1:5, ], test = iris[6:10, ]), 
         envir = globalenv())
  on.exit(rm("data_split", envir = globalenv()))
  
  out <- resampleData(.data = threecommonfactors, .resample_method = "bootstrap",
                      .R = 3, .seed = 1)
  expect_length(out, 3)
  expect_equal(dim(out[[1]]), dim(threecommonfactors))
  
  out <- resampleData(.data = threecommonfactors, .resample_method = "jackknife")
  expect_length(out, nrow(threecommonfactors))
})
