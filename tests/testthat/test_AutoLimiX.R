test_that("AutoLimiX is registered for cuda only", {
  skip_if_not_installed("mlr3extralearners")

  auto = mlr_auto$get("limix")
  expect_equal(auto$devices, "cuda")
  expect_equal(auto$model, "LimiX-2")
  expect_false(auto$check(tsk("penguins"), devices = "cpu"))
})

test_that("AutoLimiX can be constructed for the cpu and another model", {
  skip_if_not_installed("mlr3extralearners")

  auto = AutoLimiX$new(devices = c("cpu", "cuda"), model = "LimiX-2M")
  expect_set_equal(auto$devices, c("cpu", "cuda"))
  expect_equal(auto$model, "LimiX-2M")
  expect_error(AutoLimiX$new(devices = "tpu"), "devices")
  expect_error(AutoLimiX$new(model = "LimiX-3"), "model")
})

test_that("AutoLimiX removes LimiX-2 from tasks with more than 10 classes", {
  skip_if_not_installed("mlr3extralearners")

  task = as_task_classif(data.frame(x = 1:22, y = factor(rep(letters[1:11], 2))), target = "y")
  auto = AutoLimiX$new(devices = c("cpu", "cuda"))
  expect_false(auto$check(task, devices = "cpu"))
})

test_that("AutoLimiX graph sets the model and the device", {
  skip_if_not_installed("mlr3extralearners")

  auto = AutoLimiX$new(model = "LimiX-2M")
  graph = auto$graph(tsk("penguins"), msr("classif.ce"), n_threads = 1L, timeout = 3600L, devices = "cpu")
  learner = graph$pipeops$limix$learner
  expect_class(learner, "LearnerClassifLimiXIsolated")
  expect_equal(learner$param_set$values$model, "LimiX-2M")
  expect_equal(learner$param_set$values$device, "cpu")
})

test_that("AutoLimiX default design is within the search space", {
  skip_if_not_installed("mlr3extralearners")

  auto = mlr_auto$get("limix")
  walk(list(tsk("penguins"), tsk("mtcars")), function(task) {
    design = auto$design_default(task)
    search_space = auto$search_space(task)
    expect_set_equal(setdiff(names(design), "branch.selection"), search_space$ids())
    expect_true(search_space$check_dt(design[, search_space$ids(), with = FALSE]))
  })
})
