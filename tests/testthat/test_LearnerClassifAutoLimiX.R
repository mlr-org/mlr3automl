test_that("LearnerClassifLimiXIsolated works when mlr3torch is loaded", {
  skip_on_cran()
  skip_if_auto_not_installed("limix")
  skip_if_not_installed("mlr3torch")

  # mlr3 loads mlr3torch in the encapsulation callr session when it is loaded in this process
  loadNamespace("mlr3torch")

  task = tsk("penguins")
  task$filter(c(1:10, 153:162, 277:286))
  auto = AutoLimiX$new(model = "LimiX-2M")
  graph = auto$graph(task, msr("classif.ce"), n_threads = 1L, timeout = 3600L, devices = "cpu")
  learner = as_learner(graph)
  learner$predict_type = "prob"
  learner$train(task)
  pred = learner$predict(task)

  expect_prediction_classif(pred)
  expect_equal(colnames(pred$prob), task$class_names)
})

test_that("LearnerClassifAutoLimiX works", {
  # limix is registered for cuda only, so the end-to-end test runs a variant that also allows the cpu
  # and uses the small checkpoint
  mlr_auto$add("limix", function() AutoLimiX$new(devices = c("cpu", "cuda"), model = "LimiX-2M"))
  on.exit(mlr_auto$add("limix", function() AutoLimiX$new()), add = TRUE)

  task = tsk("penguins")
  task$filter(c(1:10, 153:162, 277:286))

  # every evaluation loads the weights in its own callr session,
  # so the budget is kept at the minimum that still exercises the initial design and one mbo proposal
  test_classif_learner("limix", task = task, initial_design_size = 1, n_evals = 2)
})
