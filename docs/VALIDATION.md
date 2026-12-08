# Validation

Causality is checked two ways.

1. **Agreement with established packages.** `tests/test_reference.R` runs each
   estimator next to a package this project did not write and requires the
   numbers to agree to machine precision: AER and sandwich for
   instrumental variables, MatchIt and sandwich for matching, sandwich for clustered and
   heteroskedasticity consistent errors, nlme for the interrupted time series, quadprog for the
   synthetic control weights, and base R for the t tests. The wild cluster
   bootstrap and the Anderson and Rubin interval are checked against plain
   loops that rebuild every replicate or test every candidate effect directly.
2. **Coverage.** Agreement with a package shows the arithmetic is right. It
   does not show that an interval contains the truth as often as it claims.
   `tests/validation_study.R` generates data with a known effect, runs the
   design, and counts how often the 95 percent interval contains that effect.
   The settings are chosen to be hard in the ways evaluation data are hard.

## Coverage of 95 percent intervals

500 runs per setting, so each share is good to about plus or minus 0.02.
The "Before" column is the method in use before this review, measured on the
same generated data.

| Design and setting | Method | Coverage | Before |
|---|---|---|---|
| Matching, curved outcome, 500 people | Adjusted within matched pairs, pair clustered errors | 0.958 | 0.735 (paired difference) |
| Control group over time, 6 units | Wild cluster bootstrap, Webb weights | 0.952 | 0.792 (unit bootstrap) |
| Control group over time, 10 units | Wild cluster bootstrap, Webb weights | 0.936 | |
| Control group over time, 30 units | Wild cluster bootstrap, Webb weights | 0.944 | |
| Interrupted time series, 24 periods | REML, first order carryover, Satterthwaite | 0.904 | 0.756 (Newey and West) |
| Interrupted time series, 48 periods | REML, first order carryover, Satterthwaite | 0.938 | 0.802 (Newey and West) |
| Interrupted time series, 96 periods | REML, first order carryover, Satterthwaite | 0.938 | 0.855 (Newey and West) |
| Control group over time, paths differ by a trait, 80 units | Doubly robust, Rao and Wu unit bootstrap | 0.950 | |
| Comparison series, 24 periods each | REML, carryover within each series | 0.912 | |
| Comparison series, 48 periods each | REML, carryover within each series | 0.952 | |
| Regression discontinuity, curved outcome, 500 people | Bias corrected | 0.928 | 0.810 (conventional) |
| Regression discontinuity, curved outcome, 2000 people | Bias corrected | 0.944 | 0.520 (conventional) |
| Fuzzy cutoff, take up rises by 0.6 | Bias corrected Anderson and Rubin set | 0.944 | |
| Density test at the cutoff, no sorting | McCrary | 0.944 | |
| Instrumental variables, strong, uneven spread | Anderson and Rubin, HC1 | 0.946 | 0.848 (common variance) |
| Instrumental variables, weak, uneven spread | Anderson and Rubin, HC1 | 0.962 | |
| Switching replications, 40 units, three waves | Stratified unit bootstrap, Rao and Wu | 0.926 | 0.900 (plain unit bootstrap) |
| Synthetic control, 30 donors | Placebo spread | 0.988 | |
| Posttest only, uneven groups | Welch | 0.946 | |
| Pretest posttest | Paired t | 0.942 | |

## What the settings are

- **Matching.** Enrollment leans on two traits, and the outcome leans on one of
  them with a curve. Pairing alone leaves some imbalance; the adjustment within
  pairs removes it (Ho, Imai, King, and Stuart 2007; Abadie and Imbens 2011),
  and clustering on the pair is valid for matching without replacement (Abadie
  and Spiess 2022).
- **Control group over time.** Half the units adopt at period 5 of 8. Errors
  carry half of each period into the next within a unit, and treated units are
  noisier. With six units, three treated, the usual clustered formula and a
  bootstrap over units both run short; the wild cluster bootstrap (Cameron,
  Gelbach, and Miller 2008) with the six point weights of Webb (2023) does not.
- **Interrupted time series.** A level drop halfway through a series whose
  errors carry half of each period into the next. Turner and colleagues (2021)
  compared six methods on settings like these and recommended REML with
  Satterthwaite degrees of freedom; Newey and West errors fell short in every
  series length tried here.
- **Trait adjustment.** Units' paths over time depend on a trait that also
  makes them likelier to adopt, so the plain estimate is biased by about one
  standard deviation. The doubly robust estimator (Sant'Anna and Zhao 2020)
  removes the bias; its bootstrap over units, drawing one fewer unit than
  each group holds, keeps the coverage.
- **Comparison series.** A shock both series share lowers them both at the
  interruption, and the program lowers the treated series by a further two.
  A single series would credit the program with the shared shock; the
  comparison series removes it (Linden 2015). Short series cover a little
  under 95 percent, as with a single series.
- **Regression discontinuity.** The curved outcome from the simulations of
  Calonico, Cattaneo, and Titiunik (2014), calibrated to Lee's election data.
  A straight line fit near the cutoff leaves bias that a conventional interval
  ignores. The bias corrected interval, taken from a window shrunk by n to the
  power minus one twentieth (Calonico, Cattaneo, and Farrell 2020), allows
  for it.
- **Fuzzy cutoff.** Crossing the cutoff raises take up by 0.6 rather than
  deciding it. The effect is the outcome jump over the take up jump (Hahn,
  Todd, and Van der Klaauw 2001), and the range is the Anderson and Rubin
  set built from the bias corrected fits, which stays honest when the take
  up jump is small (Feir, Lemieux, and Marmer 2016).
- **Instrumental variables.** The spread of the outcome grows with the
  instrument. The Anderson and Rubin set keeps its coverage at any first stage
  strength (Lee, McCrary, Moreira, and Porter 2022). When the instrument is
  weak it is often unbounded, which is the honest answer, and the app says so.
- **Switching replications.** Three waves of ten units and ten that never
  adopt, with an effect that grows by half a point each period after adoption.
  The ordinary two way fixed effects estimate is biased here; the wave by wave
  estimate (Callaway and Sant'Anna 2021) is not. Drawing one fewer unit than
  each stratum holds, the rescaling of Rao and Wu (1988), corrects the narrow
  intervals a plain bootstrap gives with ten units per wave.
- **Synthetic control.** One treated unit within the range of 30 donors. The
  placebo spread interval is conservative: it covers more often than 95
  percent, because placebo units are fit less closely than the treated unit.
  The ranking of the treated unit among the placebos is reported beside it.

## Known limits

- An interrupted time series of 24 periods or fewer covers about 90 percent of
  the time even with the REML fit. Short series are hard for any method; the
  app warns when either side of the interruption has fewer than eight periods.
- Switching replications with ten units per wave covers about 93 percent of
  the time.
- Coverage assumes the design's own assumption holds: parallel paths, no
  sorting at the cutoff, an instrument with no other route to the outcome. The
  app checks each of these where the data allow, but no interval can repair a
  broken design.

## Planning

The planning formulas were checked two ways. For two groups and for a
paired design they agree with R's power.t.test to within one point of power.
For every design, the smallest detectable effect from the formula was run
through the app's own estimator on simulated studies of the planned size, and
the share that found the effect was compared with the 80 percent the formula
promised:

| Design | Simulated power at the formula's 80 percent |
|---|---|
| Two groups, posttest only | 0.80 |
| Pretest posttest | 0.85 |
| Matching | 0.86 |
| Control group over time | 0.80 |
| Switching replications | 0.87 |
| Interrupted time series | 0.74 |
| Comparison series | 0.78 |
| Instrumental variables | 0.74 |
| Synthetic control | 0.88 |
| Regression discontinuity | 0.97 |

Matching, switching replications, synthetic control, and regression
discontinuity come out conservative, the time series
designs and instrumental variables a little optimistic. The Plan view says so
and offers the simulation check, which uses the estimator as it runs.

## The Bayes factor

The evidence layer uses a Cauchy prior of width 0.707 standard deviations on
the effect (Rouder and colleagues 2009) with a t likelihood for the estimate,
on the design's own degrees of freedom. For a one sample design it matches the
JZS t test Bayes factor of the BayesFactor package to within 5 percent for
samples of ten, and within 1 percent from fifty, across 400 generated samples
with Bayes factors below 100, the range where its verbal band can change. A
normal likelihood, used before this review, overstated the evidence by as much
as 200 times in samples of ten.

## Running it

```bash
cd ~/Documents/Coding/Git/apps/shiny/causality
Rscript tests/validation_study.R
```

Set `CAUSALITY_REPS` to change the number of runs per setting. The default,
500, takes a few minutes on a laptop with several cores.
