# Motor Insurance Pricing with GLMs (R)

A general insurance pricing project on French motor third-party liability data. It builds a frequency GLM, tests a severity GLM, combines them into a pure premium, and (planned) models a no-claims discount (NCD) system as a Markov chain.

Built in R only. Skills used: GLMs (Poisson, quasi-Poisson, Gamma), model diagnostics, out-of-sample validation, and actuarial pricing concepts from IFoA CS1, CB2, CM1.

## Data

- `freMTPL2freq` (policy-level exposure, claim counts, rating factors) and `freMTPL2sev` (individual claim amounts) from the `CASdatasets` R package.
- 677,540 policies.

## Stage 1: Data preparation

- Cleaned the policy and claim tables and joined them at policy level.
- Checked that `ClaimNb` matches the number of claim records for all 677,540 policies.
- Capped individual claim amounts at about 152,000 and verified the cap was applied correctly. This gives `TotalClaimCapped` and `AvgClaimCapped`.
- Exposure is capped at 1, because motor policies are generally one year.

## Stage 2: Frequency model

**Exploration.** One-way frequency tables and plots for driver age (13 bands), bonus-malus (7 bands), vehicle power (4 to 10+), vehicle age (banded with a 21+ top bin) and the categorical factors. `Area` and `Density` carry the same information, so only `Area` is used in the models.

**Claim count cap.** A few policies have extreme claim counts (up to 16). I kept the original `ClaimNb` and created `ClaimNb_cap` (capped at 4). The cap removes 39 claims (0.15%) across the whole portfolio, 30 in the training set. Overall frequency is 0.07382 raw and 0.07371 capped.

**Split.** 70% train and 30% test, seed 2026: 474,278 training and 203,262 test policies.

**Reference levels.** For each factor, the reference level is the level with the most exposure, which gives stable estimates and an interpretable intercept. The reference profile is: age 48 to 52, bonus-malus 50 or below, vehicle power 6, vehicle age 11 to 15, Area C, brand B1, regular fuel, Centre region. I checked that every factor level appears in the training set.

**Model.** Poisson GLM with a log link and an `offset(log(Exposure))`, using eight rating factors, fitted once on `ClaimNb` and once on `ClaimNb_cap`.

| Check (test set) | Raw model | Capped model |
|---|---|---|
| Poisson deviance vs `ClaimNb_cap` | 48,483.6 | 48,481.5 |
| Poisson deviance vs `ClaimNb` | 48,601.5 | 48,600.7 |

The two models are effectively identical, so the capped model is used. Total claims on the test set: 7,843 actual vs 7,925 predicted (about 1% over).

**Overdispersion.** The Pearson dispersion is 1.74, so the Poisson standard errors are too small. The model is refitted as quasi-Poisson, which keeps the same coefficients and scales the standard errors by about 1.32. The reported relativity intervals use the quasi-Poisson correction.

**Findings.**

- Bonus-malus is by far the strongest factor: relativities rise from 1.67 (50 to 60) to 9.26 (above 120).
- Driver age is second. Ages 17 to 20 are about 1.19 and ages 25 to 32 are about 0.53, relative to the 48 to 52 base. The young-driver effect is measured after allowing for bonus-malus, because young drivers sit mostly in high bonus-malus bands.
- Area relativities rise from 0.87 (A) to 1.32 (F), and diesel vehicles are about 1.17.
- Dropping a whole factor raises the deviance by 3,721 (bonus-malus), 753 (driver age), 207 (area), 205 (vehicle age), 172 (brand), 149 (region), 96 (vehicle power) and 90 (fuel). Most individual region and brand levels are not clearly different from their reference level.
- Actual vs expected claims by bonus-malus band is within about one standard error for six of seven bands. The top band (above 120) has 160 actual vs 130 expected claims (about 2.2 standard errors), a mild under-prediction on thin volume.

Full relativity table with 95% intervals: `outputs/relativities_quasi.csv`.

## Stage 3: Severity and pure premium

- Severity data: 17,525 training claim records with at least one claim. About 42% sit on five repeated amounts (1204, 1128.12, 1172, 1128, 602), and the rest are highly dispersed.
- A Gamma log-link GLM (weights = number of claims, dispersion 9.4) did not beat a constant severity on the test set (Gamma deviance 11,165 vs 11,145). Refits excluding the repeated amounts improved the deviance by at most 0.6% on a subset filtered by the response itself, so they were not used.
- **Final model:** pure premium = frequency (quasi-Poisson GLM on capped counts) x constant average severity of 1,926 (amounts capped at 152,000).
- Baseline pure premium for the reference profile: **88.28 per policy-year** (0.0458 claims x 1,926).
- Test set total loss: 15,265,424 predicted vs 15,258,076 actual (0.05% difference).
- Decile lift chart (`outputs/lift_chart.png`): predicted pure premium rises from about 62 to 385 per policy-year, and actual loss follows the trend (48 to 428). The top decile is under-predicted by about 10% and the bottom over-predicted, consistent with noise from large claims.

## Limitations

- Claim amounts are capped at 152,000, with no large-loss loading.
- Severity is constant, so risk differentiation comes from frequency only.
- No credibility adjustment for thin levels, for example some regions and brands.
- Bonus-malus is a strong predictor but is itself an outcome of past claims, which matters for how the rating structure would be used in practice.

## Next steps

- NCD system modelled as a Markov chain: transition matrix, long-run distribution, and the effect on average premium.
- Optional: chain ladder reserving.
- Possible improvements: smooth terms for bonus-malus, merging sparse levels, a large-loss loading, and a Tweedie model as a one-step cross-check.

## Reproducing the results

1. Install R and the `CASdatasets` package, and load `freMTPL2freq` and `freMTPL2sev`.
2. Run the scripts in order: Stage 1 (data preparation), Stage 2 (frequency GLM), Stage 3 (severity and pure premium).
3. Outputs are written to `outputs/`. Fitted model objects (`.rds`) are not committed because of their size.
