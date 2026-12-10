#!/bin/sh
# Smoke test of the f1030 chain (40-tree models; outputs under */smoke/).
# the checkout this script sits in (REPO_ROOT_W: the same path as C:/... for R on Windows)
REPO_ROOT="$(cd "$(dirname "$0")/../../.." && pwd)"
REPO_ROOT_W="$(cd "$REPO_ROOT" && (pwd -W 2>/dev/null || pwd))"
cd "$REPO_ROOT"
R="/c/Program Files/R/R-4.5.1/bin/Rscript.exe"
L=research/methods/vote_scoring/deploy/logs
export SMOKE=1 SR_ROOT="$REPO_ROOT_W" SR_FRAME=f1030
SR_WINDOW=deploy SR_SEED=117 "$R" research/methods/v270_seed_replicates/mine_national_seed.R > $L/smoke_mine_deploy.log 2>&1 || { echo FAIL mine deploy; exit 1; }
for sd in 117 118 119; do
  SR_WINDOW=fy2022 SR_SEED=$sd "$R" research/methods/v270_seed_replicates/mine_national_seed.R > $L/smoke_mine_fy2022_$sd.log 2>&1 || { echo FAIL mine fy2022 $sd; exit 1; }
done
SR_WINDOW=fy2022 "$R" research/methods/vote_scoring/deploy_table.R > $L/smoke_table.log 2>&1 || { echo FAIL table; exit 1; }
SR_WINDOW=deploy "$R" research/methods/vote_scoring/export_vote_rules.R > $L/smoke_export.log 2>&1 || { echo FAIL export; exit 1; }
echo SMOKE VOTE OK
