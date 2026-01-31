subfolder_scripts_analysis = file.path(base_dir, "data_analysis/scripts")
# source(file.path(subfolder_scripts_analysis, "run_simulations.R"))
source(file.path(subfolder_scripts_analysis, "helper_run_simulations.R"))
#
source(file.path(subfolder_scripts_analysis, "helper.R"))
source(file.path(subfolder_scripts_analysis, "preprocessing.R"))
source(file.path(subfolder_scripts_analysis, "preprocessing_rstan.R"))
#
source(file.path(subfolder_scripts_analysis, "fit_models/fit_adaptive_lasso_2step.R"))
source(file.path(subfolder_scripts_analysis, "fit_models/fit_adaptive_lasso_2step_parallel.R"))


source(file.path(subfolder_scripts_analysis, "fit_models/fit_NEX_brms.R"))
source(file.path(subfolder_scripts_analysis, "fit_models/fit_BHA_2step_brms.R"))
source(file.path(subfolder_scripts_analysis, "fit_models/fit_EXNEX_2step_stan.R"))
source(file.path(subfolder_scripts_analysis, "fit_models/fit_lmer_stratified_parallel.R"))
source(file.path(subfolder_scripts_analysis, "fit_models/fit_lmer_stratified.R"))





