#!/usr/bin/env bash
# Rebuilds the monthly near-surface wind base LPJmL is forced with, 1901-2019,
# from the ISIMIP files it was originally assembled from. Wind is a *hard*
# LPJmL input -- readclimate() aborts with ERROR130/ERROR131 on a year outside
# the file range rather than holding the last year constant -- so this series
# caps the run length (issue #340).
#
# The base has two provenance segments, and they are NOT the same release:
#
#   1901-2016  ISIMIP2a  HistObs/GSWP3-W5E5  wind_gswp3-w5e5_<chunk>.nc4
#             "GSWP3 ... bias-adjusted to W5E5 with ISIMIP3BASD v2.4.1
#              for ISIMIP2a", published 18 June 2020. Variable `wind`.
#   2017-2019  ISIMIP3a  obsclim/GSWP3-W5E5  ..._sfcwind_..._2011_2019.nc
#             "GSWP3 v1.09 bias-adjusted to W5E5 v2.0 with ISIMIP3BASD
#              v2.5.0 (1901-1978) combined with W5E5 v2.0 (1979-2019)".
#              Variable `sfcwind`, renamed to `wind` here.
#
# ISIMIP2a stops at 2016 and ISIMIP3a stops at 2019 (W5E5 ends there; the
# v1.1-v1.3 releases are corrections, not extensions), which is why the series
# is spliced at all, and why 2020-2023 comes from ERA5 instead -- see
# fetch_era5_wind.py and extend_lpjml_wind() in prepare_spatialize_all.R.
#
# Both ISIMIP variables are scalar wind *speed*, not u/v components, so a
# monthly mean of the published field is the mean speed. There is no vector
# averaging to get wrong here.
#
# VERIFIED AGAINST THE PIN (2026-08-26, issue #371). Every one of the 1428
# monthly steps in `lpjml-wind-isimip-1901-2019` was reproduced from the URLs
# above and compared value for value:
#   1901-2016  all 12 ISIMIP2a chunks, 1392 steps: max |diff| = 0, exactly
#   2017-2019  the ISIMIP3a chunk,       36 steps: max |diff| = 0, exactly
# Not "within tolerance" -- bit-identical, because both sides are `cdo monmean`
# over the same float32 daily field. `validation/lpjml_wind_provenance.R`
# re-runs the ISIMIP2a half of that audit on demand.
#
# The 2016 overlap between the two rounds was also measured, since the splice
# assumes they agree: over 720x360x12, max |2a - 3a| = 7.87e-05 m/s and
# mean |2a - 3a| = 1.27e-06 m/s, against a global mean of 6.32887 m/s. That is
# float32 round-off (ISIMIP3a stores the field bit-groomed), not a release
# difference, so the joint needs no correction -- as issue #371 assumed.
#
# DO NOT "SIMPLIFY" THIS BY TAKING 1901-2016 FROM ISIMIP3a TOO -- not without
# a decision. ISIMIP3a publishes sfcwind for 1901-2019, so fetching one
# dataset instead of two looks like an obvious cleanup. What that swap would
# and would not change is measured below: issue #929, re-measured 2026-09-09
# against the pin and three freshly downloaded ISIMIP3a decades.
#
# WHICH YEARS IT TOUCHES: 1901-1978, and nothing else. ISIMIP3a is "combined
# with W5E5 v2.0 (1979-2019)" and, empirically, so is ISIMIP2a -- over
# 1981-1990 the two releases agree at max |2a - 3a| = 1.55e-04 m/s across
# 720x360x120, float32 round-off, the same order as the 2016 check above.
# Only the bias-adjusted era (v2.4.1 vs v2.5.0) differs at all.
#
# HOW MUCH. Measured over 1901-1910 and again over 1941-1950, which agree to
# two digits, so one decade is representative:
#
#                                     1901-1910  1941-1950  1981-1990
#   area-weighted global mean 2a       6.105586   6.052855   6.066486
#   area-weighted global mean 3a       6.105565   6.052933   6.066486
#   area-weighted mean |2a - 3a|         0.0386     0.0381     1e-06
#   p99  |2a - 3a| over cell-months      0.180      0.178      0
#   max  |2a - 3a| over cell-months      2.552      2.561      1.55e-04
#
# AT WHICH GRAIN -- this is the part #371 read wrong, and it is the whole
# question. Over the 58795 land cells LPJmL simulates, 1901-1910:
#
#   individual cell-months        mean 0.0367  p99 0.180  max 1.332 m/s
#   per-cell seasonal cycle       mean 0.0347  p99 0.168  max 1.003 m/s
#     (the ten Januaries averaged, and so on -- the grain LPJmL sees, since
#      it interpolates the monthly field to daily)
#   per-cell decadal mean         mean 0.0020  p99 0.012  max 0.081 m/s
#
# The difference survives seasonal averaging and dies under annual averaging:
# 88.8% of its variance is a fixed per-cell seasonal signal that repeats every
# year. ISIMIP3BASD v2.5.0 therefore does NOT redistribute wind spatially --
# every land cell keeps its own annual mean to within 0.081 m/s, p99 0.012,
# 0.35% of the local mean (0.256 m/s worst over all 259200 cells, ocean
# included). It reshapes the seasonal cycle WITHIN each cell.
#
# So a per-cell ANNUAL-mean check would see almost nothing, while a per-cell,
# per-CALENDAR-MONTH check catches it at once. That is the check to run if the
# base is ever swapped. (#371 quoted "p99 = 0.620 m/s, ~1% of cell-months":
# the mean and the max above reproduce exactly, but that percentile does not.
# 0.62 m/s is exceeded by 0.005% of cell-months, not 1% -- it is the p99.99,
# not the p99.)
#
# WHAT IT WOULD DO TO A RUN. In this configuration wind reaches exactly one
# process: NH3 volatilization from soil NH4 (src/soil/volatilization.c, after
# Montes et al. 2009 Eq. 19), whose mass-transfer coefficient goes as
# wind^0.8. It does NOT reach evapotranspiration -- LPJmL's petpar() takes
# radiation and temperature only -- and SPITFIRE's wind terms are inert
# because lpjml_config.cjson sets "fire" : "globfirm". The flux change is
# therefore exactly the wind^0.8 change, over land cells:
#
#   annual              signed -0.020%   mean |.| 0.052%   max 1.20%
#   per calendar month  signed +-0.35%   mean |.| 0.94%    max 23%
#
# Small in the annual integral, less so where fertiliser lands in one month;
# and the spinup recycles 1901-1905 shuffled (nspinyear = 5) for 300 years, so
# the affected decade also sets the state the whole run starts from. Only an
# LPJmL run can say what the model does with that, and none was made.
#
# The upside would be consistency with rsds/rlds, which are pure ISIMIP3a --
# though temp, prec and wetdays already come from CRU TS, so the forcing set
# is a mosaic either way. The decision is the maintainer's: issue #929.
#
# Segment 1 alone streams ~31 GB of daily global fields. Each chunk is reduced
# to monthly means and the daily file deleted immediately, so peak disk stays
# ~3 GB instead of ~34 GB.
set -euo pipefail
shopt -s nullglob
export LC_COLLATE=C

# Usage: fetch_isimip_wind.sh [dest_dir]
#
# Provenance script, not part of a normal run. The product it builds is pinned
# (lpjml-wind-isimip-1901-2019) and fetched by download_climate.R, because
# rebuilding it streams ~34 GB of daily files. Run this only to regenerate the
# pinned artefact from source -- for a different year range, a corrected
# ISIMIP release, or to audit the pin.
#
# Requires: curl, cdo.

BASE_2A="https://files.isimip.org/ISIMIP2a/InputData/climate_co2/climate/HistObs/GSWP3-W5E5"
BASE_3A="https://files.isimip.org/ISIMIP3a/InputData/climate/atmosphere/obsclim/global/daily/historical/GSWP3-W5E5"
DEST="${1:-${WHEP_L_FILES_DIR:-LPJmL_inputs}/wind}"
WORK="$DEST/.work"
LOG="$DEST/fetch.log"
mkdir -p "$WORK"

# ISIMIP2a ships wind in ten-year chunks; the last one is short (2011-2016).
CHUNKS_2A=(
  1901_1910 1911_1920 1921_1930 1931_1940 1941_1950 1951_1960
  1961_1970 1971_1980 1981_1990 1991_2000 2001_2010 2011_2016
)

# The ISIMIP3a chunk holding 2017-2019. It also covers 2011-2016, which
# overlaps segment 1; only 2017-2019 is kept, so the ISIMIP2a release stays
# authoritative wherever it reaches.
CHUNK_3A="2011_2019"
TAIL_YEARS="2017/2019"
EXPECTED_PIECES=$((${#CHUNKS_2A[@]} + 1))
EXPECTED_STEPS=1428

TMP_FILES=()
cleanup() {
  if [ "${#TMP_FILES[@]}" -gt 0 ]; then
    rm -f "${TMP_FILES[@]}"
  fi
}
trap cleanup EXIT

say() { printf '%s %s\n' "$(date +%H:%M:%S)" "$*" >>"$LOG"; }
: >"$LOG"
say "start; dest=$DEST"

failures=0

# ---- Segment 1: ISIMIP2a daily `wind` -> monthly means ----------------
for chunk in "${CHUNKS_2A[@]}"; do
  monthly="$WORK/wind_monthly_${chunk}.nc"
  if [ -s "$monthly" ]; then
    say "2a $chunk: monthly already present, skip"
    continue
  fi
  daily_tmp="$WORK/wind_daily_${chunk}.nc4.tmp.$$"
  monthly_tmp="${monthly}.tmp.$$"
  TMP_FILES+=("$daily_tmp" "$monthly_tmp")
  url="$BASE_2A/wind_gswp3-w5e5_${chunk}.nc4"
  say "2a $chunk: downloading"
  if ! curl -sfL --max-time 7200 -o "$daily_tmp" "$url"; then
    say "2a $chunk: DOWNLOAD FAILED, skipping"
    rm -f "$daily_tmp"
    failures=$((failures + 1))
    continue
  fi
  sz=$(wc -c <"$daily_tmp" | tr -d ' ')
  say "2a $chunk: got $((sz / 1000000)) MB, reducing to monthly"
  if cdo -s monmean "$daily_tmp" "$monthly_tmp" 2>>"$LOG" && [ -s "$monthly_tmp" ]; then
    mv -f "$monthly_tmp" "$monthly"
    steps=$(cdo -s ntime "$monthly" 2>/dev/null || echo "?")
    say "2a $chunk: monthly ok ($steps steps)"
  else
    say "2a $chunk: CDO monmean FAILED"
    rm -f "$monthly_tmp"
    failures=$((failures + 1))
  fi
  # Free the ~2.7 GB immediately; the monthly product is what LPJmL reads.
  rm -f "$daily_tmp"
done

# ---- Segment 2: ISIMIP3a daily `sfcwind` -> monthly means, 2017-2019 --
tail_monthly="$WORK/wind_monthly_2017_2019.nc"
if [ -s "$tail_monthly" ]; then
  say "3a tail: monthly already present, skip"
else
  daily_tmp="$WORK/sfcwind_daily_${CHUNK_3A}.nc.tmp.$$"
  tail_tmp="${tail_monthly}.tmp.$$"
  TMP_FILES+=("$daily_tmp" "$tail_tmp")
  url="$BASE_3A/gswp3-w5e5_obsclim_sfcwind_global_daily_${CHUNK_3A}.nc"
  say "3a $CHUNK_3A: downloading"
  if ! curl -sfL --max-time 7200 -o "$daily_tmp" "$url"; then
    say "3a $CHUNK_3A: DOWNLOAD FAILED"
    rm -f "$daily_tmp"
    failures=$((failures + 1))
  else
    sz=$(wc -c <"$daily_tmp" | tr -d ' ')
    say "3a $CHUNK_3A: got $((sz / 1000000)) MB, reducing to monthly"
    # -chname last: LPJmL is configured with input.wind.var = "wind", so the
    # ISIMIP3a name must match segment 1 before the two can be merged.
    if cdo -s -chname,sfcwind,wind -selyear,"$TAIL_YEARS" -monmean \
      "$daily_tmp" "$tail_tmp" 2>>"$LOG" && [ -s "$tail_tmp" ]; then
      mv -f "$tail_tmp" "$tail_monthly"
      steps=$(cdo -s ntime "$tail_monthly" 2>/dev/null || echo "?")
      say "3a tail: monthly ok ($steps steps)"
    else
      say "3a tail: CDO reduction FAILED"
      rm -f "$tail_tmp"
      failures=$((failures + 1))
    fi
    rm -f "$daily_tmp"
  fi
fi

# ---- Merge into one 1901-2019 monthly series -------------------------
target="$DEST/wind_gswp3-w5e5_1901_2019_monthly.nc"
pieces=("$WORK"/wind_monthly_*.nc)
n="${#pieces[@]}"
if [ "$n" -ne "$EXPECTED_PIECES" ]; then
  say "expected $EXPECTED_PIECES monthly pieces, found $n; refusing partial merge"
  failures=$((failures + 1))
else
  target_tmp="${target}.tmp.$$"
  TMP_FILES+=("$target_tmp")
  say "merging $n pieces"
  if cdo -s -O mergetime "${pieces[@]}" "$target_tmp" 2>>"$LOG" && [ -s "$target_tmp" ]; then
    steps=$(cdo -s ntime "$target_tmp" 2>>"$LOG" || echo 0)
    # 1901-2019 inclusive is 119 years x 12 months. Anything else means a
    # chunk failed to download and the series has a hole -- which LPJmL will
    # not report as a hole, it will simply force the wrong years.
    if [ "$steps" != "$EXPECTED_STEPS" ]; then
      say "ERROR: expected $EXPECTED_STEPS monthly steps for 1901-2019, got $steps"
      rm -f "$target_tmp"
      failures=$((failures + 1))
    else
      mv -f "$target_tmp" "$target"
      say "merged -> $(basename "$target") ($steps steps)"
    fi
  else
    say "MERGE FAILED"
    rm -f "$target_tmp"
    failures=$((failures + 1))
  fi
fi

if [ "$failures" -gt 0 ]; then
  say "FAILED ($failures error(s))"
  exit 1
fi

say "done"
