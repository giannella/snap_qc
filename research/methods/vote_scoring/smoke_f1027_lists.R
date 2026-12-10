# Smoke test of the f1027 list builder (40-tree models; research/methods/f1027_lists/smoke/)
setwd(Sys.getenv("SR_ROOT", here::here()))
Sys.setenv(SMOKE = "1", V250_OUT_DIR = "research/methods/f1027_lists")
reg_model_data <- readRDS("additional_data/reg_model_data.rds")
RESUME_FROM_CHECKPOINT <- TRUE
source("research/methods/v250_build_staged_lists_utilsua_v2.R")
cat("SMOKE LISTS OK\n")
