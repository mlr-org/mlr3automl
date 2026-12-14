#' @title Classification LimiX Auto Learner
#'
#' @description
#' Classification auto learner.
#'
#' @template param_id
#' @template param_rush
#'
#' @return Object of class [R6::R6Class] and `LearnerClassifAutoLimiX`.
#'
#' @templateVar id classif.auto_limix
#' @templateVar packages c("mlr3extralearners", "callr")
#' @template example_learner
#'
#' @export
LearnerClassifAutoLimiX = R6Class(
  "LearnerClassifAutoLimiX",
  inherit = LearnerClassifAuto,
  public = list(
    #' @description
    #' Creates a new instance of this [R6][R6::R6Class] class.
    initialize = function(id = "classif.auto_limix", rush = NULL) {
      super$initialize(id = id, learner_ids = "limix", rush = rush)
    }
  )
)

#' @include aaa.R
learners[["classif.auto_limix"]] = LearnerClassifAutoLimiX
