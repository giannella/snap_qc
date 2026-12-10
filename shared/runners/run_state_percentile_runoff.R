# Runner: EXPLORATORY state-scale percentile runoff (benp vs persize).
# Driver: research/methods/state_percentile_runoff_v2.R (the new S37).
# Usage:
#   "C:\Program Files\R\R-4.5.1\bin\Rscript.exe" shared/runners/run_state_percentile_runoff.R > pctl_runoff.log 2>&1
setwd(Sys.getenv("SR_ROOT", here::here()))
reg_model_data <- readRDS("additional_data/reg_model_data.rds")
RESUME_FROM_CHECKPOINT <- TRUE
source("research/methods/state_percentile_runoff_v2.R")
