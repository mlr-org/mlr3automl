test_that("LearnerRegrAutoLimiX works", {
  # limix is registered for cuda only, so the end-to-end test runs a variant that also allows the cpu
  # and uses the small checkpoint
  mlr_auto$add("limix", function() AutoLimiX$new(devices = c("cpu", "cuda"), model = "LimiX-2M"))
  on.exit(mlr_auto$add("limix", function() AutoLimiX$new()), add = TRUE)

  # every evaluation loads the weights in its own callr session,
  # so the budget is kept at the minimum that still exercises the initial design and one mbo proposal
  test_regr_learner("limix", initial_design_size = 1, n_evals = 2)
})
