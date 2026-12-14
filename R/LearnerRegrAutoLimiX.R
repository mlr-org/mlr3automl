#' @title Regression LimiX Auto Learner
#'
#' @description
#' Regression auto learner.
#'
#' @template param_id
#' @template param_rush
#'
#' @return Object of class [R6::R6Class] and `LearnerRegrAutoLimiX`.
#'
#' @templateVar id regr.auto_limix
#' @templateVar packages c("mlr3extralearners", "callr")
#' @template example_learner
#'
#' @export
LearnerRegrAutoLimiX = R6Class(
  "LearnerRegrAutoLimiX",
  inherit = LearnerRegrAuto,
  public = list(
    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    initialize = function(id = "regr.auto_limix", rush = NULL) {
      super$initialize(id = id, learner_ids = "limix", rush = rush)
    }
  )
)

#' @include aaa.R
learners[["regr.auto_limix"]] = LearnerRegrAutoLimiX
