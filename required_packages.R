# -------------------------------------
# Load packages
# -------------------------------------

required_packages <- c(

  "Matrix", 
  "R.utils",
  "readxl",
  "tidyverse",
  "dplyr",
  "furrr",
  #
  "lme4",
  "emmeans",
  "brms",
  "tidybayes",
  "glmnet",
  "glmmLasso",
  "posterior",
  #
  "ggplot2",
  "ggpubr",
  "gridExtra",
  #
  "Rmisc",
  "effects",
  "foreach",
  "doParallel"
)


# Missing packages
missing <- required_packages[
  !required_packages %in% rownames(installed.packages())
]

if (length(missing) > 0) {
  warning("Some packages missing: ", missing)
}

# Load packages
invisible(lapply(required_packages, library, character.only = TRUE))

