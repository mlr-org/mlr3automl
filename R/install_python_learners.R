#' @title Install Python Learners
#'
#' @description
#' Creates a conda environment and installs the packages required by the Python learners.
#' Installs the dependencies of the fastai, limix, tabfm, and tabpfn auto learners.
#' The learners share a single environment, so one `RETICULATE_PYTHON` covers all of them.
#'
#' @details
#' The environment is created under [tools::R_user_dir()] by default.
#' The environment can exceed 10GB with torch/CUDA dependencies.
#' LimiX is not released on PyPI and is installed from its GitHub repository, which requires `git`.
#' The function downloads and installs Python packages and must therefore be called explicitly by the user.
#' It is never called by any other function of the package.
#'
#' @param learners (`character()`)\cr
#'   Learners to install the Python dependencies for.
#'   One or more of `"fastai"`, `"limix"`, `"tabfm"`, and `"tabpfn"`.
#' @param envname (`character(1)`)\cr
#'   Path to the conda environment directory.
#'   Defaults to `mlr3automl-python` under [tools::R_user_dir("mlr3automl", "data")][tools::R_user_dir()].
#' @param python_version (`character(1)`)\cr
#'   Python version to use.
#'   Pinned to `"3.12"` by default so the environment is reproducible across machines.
#'
#' @return Invisibly returns the path to the Python binary in the environment.
#'
#' @examples
#' # The example is wrapped in \dontrun{} because it cannot be executed during checks.
#' # It downloads and installs conda, a Python interpreter, and several Python packages,
#' # which requires network access, several GB of disk space, and a few minutes of runtime.
#' \dontrun{
#' python = install_python_learners()
#' Sys.setenv(RETICULATE_PYTHON = python)
#' }
#' @export
install_python_learners = function(
  learners = c("fastai", "limix", "tabfm", "tabpfn"),
  envname = file.path(tools::R_user_dir("mlr3automl", which = "data"), "mlr3automl-python"),
  python_version = "3.12"
) {
  assert_subset(learners, c("fastai", "limix", "tabfm", "tabpfn"), empty.ok = FALSE)
  assert_string(envname)
  assert_string(python_version)
  require_namespaces("reticulate")

  fastai = "fastai" %in% learners

  # torch is shared by all learners.
  # fastai pins it below 2.14 because that version attaches logging handlers whose `stream` is a
  # read-only property, which `reticulate::py_capture_output()` cannot redirect. the fastai learner
  # trains inside such a capture and otherwise fails with
  # "property 'stream' of '_StderrHandler' object has no setter".
  packages = if (fastai) "torch<2.14" else "torch"
  if (fastai) {
    packages = c(
      packages,
      "torchvision",
      "torchaudio",
      "fastai",
      # fastai (<= 2.8.7) is incompatible with fastcore 2.0 but does not declare an upper bound
      "fastcore<2.0.0",
      "IPython",
      "pydicom",
      "kornia",
      "opencv-python",
      "scikit-image"
    )
  }
  if ("limix" %in% learners) {
    packages = c(packages, limix_python_packages()$packages)
  }
  if ("tabfm" %in% learners) {
    # "safetensors" is not part of the "pytorch" extra but is needed to load the weights
    packages = c(packages, "tabfm[pytorch]", "safetensors")
  }
  if ("tabpfn" %in% learners) {
    packages = c(packages, "tabpfn")
  }
  packages = unique(packages)

  reticulate::conda_create(envname = envname, python_version = python_version)
  reticulate::conda_install(envname = envname, packages = packages, pip = TRUE)
  python = reticulate::conda_python(envname)

  messagef("Python environment '%s' created successfully.", envname)
  messagef("Set `options(reticulate.python = \"%s\")` to use it.", python)
  messagef("Or set `Sys.setenv(RETICULATE_PYTHON = \"%s\")` to use it.", python)
  invisible(python)
}
