@echo off
rem Vote-scoring study, exploration window: national FY2017-18 mines on the
rem v2.7 frame (1dbe8733) at seeds 117-119, one after another (~2.4 h each).
rem Pools: research\methods\vote_scoring\fy2019\pools\  Logs: research\methods\vote_scoring\fy2019\logs\
rem See research\methods\vote_scoring\design_note.md.
rem the checkout this script sits in
for %%I in ("%~dp0..\..\..") do set "REPO=%%~fI"
cd /d %REPO%
set SMOKE=
set SR_WINDOW=fy2019
set SR_FRAME=final
if not exist research\methods\vote_scoring\fy2019\logs mkdir research\methods\vote_scoring\fy2019\logs
for %%S in (117 118 119) do (
  set SR_SEED=%%S
  "C:\Program Files\R\R-4.5.1\bin\Rscript.exe" research\methods\v270_seed_replicates\mine_national_seed.R > research\methods\vote_scoring\fy2019\logs\mine_final_seed%%S.log 2>&1
)
echo done > research\methods\vote_scoring\fy2019\logs\ALL_DONE.txt
