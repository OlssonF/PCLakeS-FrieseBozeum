---
editor_options: 
  markdown: 
    wrap: 72
output: html_document
---

## Change log: 2026-12-09

### Summary

Fixes for (1) fraction values above 1 in `lFracForc`
(`listFracties_*.RDS`) and (2) a new cap on the daily water exchange of
each lake. Changes are limited to Section C (flows) and Section D
(fractions).

Line numbers refer to re-change lines.

### Problem

`mFracNxNy` series in `listFracties_*.RDS` contained values \> 1. (1,208
of 357,896 values, in 25 of 196 series). Per-source outgoing sums also
reached 7.4.

### Cause

- Section D, line 908 capped each channel-row at 1, but line 980 then
  summed the capped ratios over all channels connecting a lake pair.
  Several channels each close to 1 gave sums of 2-3.
- Outflow (line 761) and inflow/tracer data are not time-lagged (see NB
  at line 854), so the ratio in line 907 can exceed 1 on high-flow days.
  Exceedances clustered in Dec-Mar.

### Definition used

`mFracNxNy` = share of lake x's outflow that arrives in lake y (PCLake
treats it as how node x's outflow is split over destinations).

### Changes

**Section C: residence-time cap**

- FIX C1 (after line 791): daily inflow and outflow are scaled by a
  common factor `f = min(1, max_flow / max(total_in, total_out))`, with
  `max_flow = 0.8 * lake_area * lake_depth / 86400` (m3/s). At most 80%
  of the lake volume is exchanged per day (minimum residence time 1.25
  days). Uses the static `lake_depth` from `lakes`.

- FIX C2 (after line 797): diagnostic listing capped days per lake. -
  Effect: `mQInEpi` and `mDepthW` now use the capped flows.

**Section D: fractions**

- FIX D1 (line 919): plots sum `frac_m3s` over channels and divide by
  the source outflow once (capped at 1), instead of summing per-channel
  ratios.

- FIX D2 (replaces lines 969-986): per day and lake pair, `frac_m3s` is
  summed over all channels first, then divided once by the source lake's
  outflow.

- FIX D3: if a source's outgoing fractions sum to more than 1 on a day,
  they are rescaled proportionally; values are capped at 1 and rounded
  to 3 decimals. The number of rescaled source-days is printed. (Also
  added in some plots of these values)

- FIX D4: each series now has all days (missing days = 0). - Line 990:
  `rm()` removes `pair_day` instead of the old `df_to_df` only.

### Unchanged

- Lines 907-908 (per-channel ratio and cap): kept, only used for
  diagnostics.
- Line 761 `obs_lake_outflow_m3s` and the fraction source data use the
  uncapped channel flows, so fractions remain shares of the original
  outflow.

### Known limitations

- `dtFlowForExternalLoads` (lines 776-779) still uses uncapped inflows,
  so water and nutrient-load forcings differ on capped days.
- The 80% cap uses the static lake depth, not the running depth.
- Fractions are rescaled on days where the lag between outflow and
  inflow makes the outgoing sum exceed 1. A time lag is not implemented.

### Verification/diagnostics

Run `check_fractions.R` on the new RDS. Expected: 196 series with 1826
rows, `max(value) <= 1`, per-source sums \<= 1 (+ rounding tolerance),
plus the capped-day and rescaled-source-day counts.
