#' @title LimiX Auto
#'
#' @include mlr_auto.R
#'
#' @description
#' LimiX auto.
#'
#' LimiX predicts in context, so every prediction runs the backbone over the training rows.
#' The default checkpoint `"LimiX-2"` has 400 million parameters.
#' This is too slow to be useful on the CPU, so the auto is registered for `"cuda"` only and
#' [Auto]`$check()` removes it from the search space whenever `devices` does not include `"cuda"`.
#' Construct it with `AutoLimiX$new(devices = c("cpu", "cuda"))` and re-register it in [mlr_auto] to run it
#' on the CPU anyway.
#'
#' The weights of `"LimiX-2"` are released under a non-commercial license.
#' Construct the auto with e.g. `AutoLimiX$new(model = "LimiX-16M")` and re-register it in [mlr_auto] to use
#' one of the smaller checkpoints instead.
#'
#' @template param_id
#' @template param_task
#' @template param_measure
#' @template param_n_threads
#' @template param_timeout
#' @template param_memory_limit
#' @template param_large_data_set
#' @template param_devices
#' @template param_isolate_python
#' @template section_python
#'
#' @return Object of class [R6::R6Class] and `AutoLimiX`.
#'
#' @templateVar id limix
#' @template example_auto
#'
#' @export
AutoLimiX = R6Class(
  "AutoLimiX",
  inherit = Auto,
  public = list(
    #' @field model (`character(1)`)\cr
    #' Pre-trained checkpoint of the learner.
    model = NULL,

    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    #'
    #' @param devices (`character()`)\cr
    #'   Devices the auto is allowed to run on.
    #'   Defaults to `"cuda"` only, because limix is too slow to be useful on the CPU.
    #' @param model (`character(1)`)\cr
    #'   Pre-trained checkpoint, one of `"LimiX-2"`, `"LimiX-2M"`, and `"LimiX-16M"`.
    #'   See [mlr3extralearners::mlr_learners_classif.limix] for details.
    initialize = function(id = "limix", devices = "cuda", model = "LimiX-2") {
      self$model = assert_choice(model, c("LimiX-2", "LimiX-2M", "LimiX-16M"))
      super$initialize(
        id = id,
        properties = character(0),
        task_types = c("classif", "regr"),
        packages = c("mlr3", "mlr3extralearners", "callr"),
        devices = assert_subset(devices, c("cpu", "cuda"), empty.ok = FALSE),
        n_cpu = 1L,
        n_gpu = 1L
      )
    },

    #' @description
    #' Check if the auto is compatible with the task.
    check = function(task, memory_limit = Inf, large_data_set = FALSE, devices = "cpu") {
      # the device gate of super$check() removes the auto whenever `devices` and `self$devices` are disjoint,
      # so the cuda-only registration is what keeps limix off the cpu.
      # run the cheap checks (R packages, task type, memory, devices) before the expensive python probe
      ok = super$check(task, memory_limit, large_data_set, devices)
      if (!isTRUE(ok)) {
        return(FALSE)
      }
      # LimiX-2 supports at most 10 classes
      if (self$model == "LimiX-2" && task$task_type == "classif" && length(task$class_names) > 10L) {
        lg$info("Task has more than 10 classes")
        lg$info("Remove limix from search space")
        return(FALSE)
      }
      requirements = limix_python_packages()
      ok = check_python_packages(requirements$packages, modules = requirements$modules)
      if (!isTRUE(ok)) {
        lg$info(ok)
        lg$info("Remove limix from search space")
        return(FALSE)
      }
      TRUE
    },

    #' @description
    #' Create the graph for the auto.
    graph = function(task, measure, n_threads, timeout, devices, isolate_python = TRUE) {
      assert_task(task)
      assert_measure(measure)
      assert_count(n_threads)
      assert_count(timeout)
      assert_subset(devices, c("cpu", "cuda"))
      assert_flag(isolate_python)

      require_namespaces("mlr3extralearners")

      device = if ("cuda" %in% devices) "cuda" else "cpu"

      learner = if (task$task_type == "classif") {
        LearnerClassifLimiXIsolated$new()
      } else {
        LearnerRegrLimiXIsolated$new()
      }
      learner$id = "limix"
      learner$isolate_python = isolate_python
      # "auto" selects cuda whenever it is available, which breaks the resource accounting of the cpu workers
      learner$param_set$set_values(model = self$model, device = device)

      set_threads(learner, n_threads)

      # limix ordinal encodes categorical features and handles missing values in its own preprocessing
      # pipeline, so the graph only has to keep the factor levels stable across train and predict
      po("colapply", id = "limix_character", applicator = as.factor, affect_columns = selector_type("character")) %>>%
        po("removeconstants", id = "limix_removeconstants") %>>%
        po("fixfactors", id = "limix_fixfactors") %>>%
        learner
    },

    #' @description
    #' Estimate the memory for the auto.
    estimate_memory = function(task, devices = "cpu") {
      memory_size = task$nrow * task$ncol * 8 * 10 / 1e6
      lg$info("Limix memory size: %s MB", round(memory_size))
      ceiling(memory_size)
    },

    #' @description
    #' Default hyperparameters for the learner.
    design_default = function(task) {
      xdt = data.table(limix.softmax_temperature = 0.9)
      set(xdt, j = "branch.selection", value = self$id)
      xdt
    },

    #' @description
    #' Get the search space for the auto.
    search_space = function(task) {
      # the ensemble members are configured by the inference config file and not exposed as parameters,
      # so the softmax temperature is the only hyperparameter, with the range of the hyperopt space of LimiX
      ps(limix.softmax_temperature = p_dbl(0.75, 1.0))
    }
  ),

  private = list()
)

mlr_auto$add("limix", function() AutoLimiX$new())

# python requirements of the limix learner and the modules that are probed to check them.
# LimiX is not released on PyPI, where the name "limix" belongs to an unrelated package,
# so it is installed from the GitHub repository and the module name cannot be derived from the requirement.
# huggingface_hub downloads the weights but is not declared by LimiX.
# triton is imported unconditionally by LimiX and is only a dependency of the cuda builds of torch on linux.
limix_python_packages = function() {
  packages = c("torch", "LimiX @ git+https://github.com/limix-ldm-ai/LimiX", "huggingface_hub")
  modules = c("torch", "limix", "huggingface_hub")
  if (identical(Sys.info()[["sysname"]], "Linux")) {
    packages = c(packages, "triton")
    modules = c(modules, "triton")
  }
  list(packages = packages, modules = modules)
}

# the limix learner imports python torch via reticulate.
# these subclasses keep python strictly inside the isolated callr sessions
# started with isolated_session() (see isolated_model.R)
# * .train() and .predict() run .session_train() and .session_predict() in an
#   isolated session and never touch python themselves.
# * .session_train() marshals the model, which drops the python predictor and keeps the context data,
#   so it leaves the session as a plain R object.
# * .session_predict() unmarshals the model inside the session, which reloads the pre-trained weights.
# the limix learner registers its python requirements itself when training and predicting.

#' @title LimiX Learner Isolated
#'
#' @description
#' A subclass of [mlr3extralearners::LearnerClassifLimiX] that isolates the Python environment in a callr session.
#'
#' @return Object of class [R6::R6Class] and `LearnerClassifLimiXIsolated`.
#'
#' @export
LearnerClassifLimiXIsolated = R6Class(
  "LearnerClassifLimiXIsolated",
  inherit = mlr3extralearners::LearnerClassifLimiX,
  public = list(
    #' @field isolate_python (`logical(1)`)\cr
    #' Whether to run `.train()` and `.predict()` in a fresh callr session. Set by
    #' [AutoLimiX]`$graph()`; only `FALSE` when the run's learners never load mlr3torch.
    isolate_python = TRUE,

    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    initialize = function() {
      super$initialize()
      # the isolated session must load mlr3automl to find this class
      self$packages = union(self$packages, "mlr3automl")
    }
  ),
  private = list(
    .train = function(task) {
      result = isolated_session(self, task, ".session_train", isolate = self$isolate_python)
      structure(list(pickled = result$marshaled), class = "isolated_model_pickled")
    },
    .predict = function(task) {
      isolated_session(self, task, ".session_predict", isolate = self$isolate_python)
    },
    # runs in the isolated session
    .session_train = function(task) {
      clean_reticulate_env()
      model = super$.train(task)
      list(marshaled = marshal_model(model, inplace = TRUE))
    },
    # runs in the isolated session
    .session_predict = function(task) {
      clean_reticulate_env()
      if (inherits(self$model, "isolated_model_pickled")) {
        self$model = unmarshal_model(self$model$pickled)
      }
      super$.predict(task)
    }
  )
)

#' @title LimiX Regressor Learner Isolated
#'
#' @description
#' A subclass of [mlr3extralearners::LearnerRegrLimiX] that isolates the Python environment in a callr session.
#'
#' @return Object of class [R6::R6Class] and `LearnerRegrLimiXIsolated`.
#'
#' @export
LearnerRegrLimiXIsolated = R6Class(
  "LearnerRegrLimiXIsolated",
  inherit = mlr3extralearners::LearnerRegrLimiX,
  public = list(
    #' @field isolate_python (`logical(1)`)\cr
    #' Whether to run `.train()` and `.predict()` in a fresh callr session. Set by
    #' [AutoLimiX]`$graph()`; only `FALSE` when the run's learners never load mlr3torch.
    isolate_python = TRUE,

    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    initialize = function() {
      super$initialize()
      # the isolated session must load mlr3automl to find this class
      self$packages = union(self$packages, "mlr3automl")
    }
  ),
  private = list(
    .train = function(task) {
      result = isolated_session(self, task, ".session_train", isolate = self$isolate_python)
      structure(list(pickled = result$marshaled), class = "isolated_model_pickled")
    },
    .predict = function(task) {
      isolated_session(self, task, ".session_predict", isolate = self$isolate_python)
    },
    # runs in the isolated session
    .session_train = function(task) {
      clean_reticulate_env()
      model = super$.train(task)
      list(marshaled = marshal_model(model, inplace = TRUE))
    },
    # runs in the isolated session
    .session_predict = function(task) {
      clean_reticulate_env()
      if (inherits(self$model, "isolated_model_pickled")) {
        self$model = unmarshal_model(self$model$pickled)
      }
      super$.predict(task)
    }
  )
)
