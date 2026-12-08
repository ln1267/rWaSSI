# Clean-room replacement of the monthly SAC-SMA engine

`sacSma()` (now in `inst/app/R/sacsma_engine.R`, sourced by `global.R`) replaces the
earlier engine in `global.R` that was labelled "revised based on sacsmaR
package". sacsmaR has no licence, so that code could not be redistributed
under GPL (>= 2). The new function was written without reading the earlier
body or sacsmaR. It was checked only by running the earlier function as a
black box.

## Rule followed

- Not opened, printed, searched or diffed: the body of the earlier `sacSma()`
  (`global.R` lines 744–1215 before the swap), any archived copy of it, and
  sacsmaR.
- The earlier function was only *run*, to build the golden masters and in
  black-box experiments: single steps from full storages, parameter sweeps,
  and short random sequences scored against candidate rules.
- The swap removed lines 729–1215 (the roxygen header and the function)
  using R's parser (`srcref`) to locate them, without displaying them.

## Sources consulted

| Source | Licence / status | Used for |
|---|---|---|
| `src/fland1.c` (hydromad; Yapo 1993 C translation of Anderson's NWS FLAND1, Univ. Arizona MOSCEM lineage) | GPL (>= 2) | Operation order of the soil-moisture accounting |
| `src/sacramento.c`, `src/sacramento.h` (hydromad, Felix Andrews 2010) | GPL (>= 2) | Parameter and state layout |
| `sacramento.R` (hydromad `sacramento.sim` wrapper, rWaSSI `sacSma_monthly`) | GPL (>= 2) | Interface, caller behaviour |
| Published SAC-SMA algorithm: Burnash, Ferral & McGuire (1973); Burnash (1995); NWS documentation | Published literature | Model concepts (general knowledge; no text consulted or copied) |
| `global.R` outside the earlier `sacSma()` body (its roxygen header, `f_sacramento_ranges_calibration()`, `WaSSI()`), `R/run_integrity.R` | rWaSSI | Callers, parameter ranges |
| Call lines of `sacSma()` in rWaSSI scripts | rWaSSI | Interface |
| rWaSSI replay and metric-check scripts (not distributed) | rWaSSI | Replay and metric checks |
| Outputs of the earlier `sacSma()` (black box) | — | Golden masters, inferring its behaviour |

rWaSSI modifies the bundled `src/fland1.c`: diagnostics use `Rprintf()` and
`error()` instead of `printf()` and `exit()`, and since 1.0.2 the percolation
split assigns all excess to primary free water when both lower free stores
are full, instead of evaluating 0/0. The R engine applies the same guard.

## Verification

In rWaSSI 1.0.1, lower tension storage takes primary free-water overflow up
to capacity. Upper free storage receives the remainder. The wet-soil test in
`inst/app/tests/testthat/test-sacsma-overflow.R` checks conservation with pervious and
partially impervious cover. The golden fixtures retain the pre-correction
outputs. `overflow_changed_cases.csv` identifies the cases whose results
changed by at least 1e-10 mm.

### Engine swap in rWaSSI 1.0.0

At the swap, the new engine was compared with outputs captured from the earlier
engine before any new code was written. The capture scripts and the full
comparison set are not distributed. The full set had 2,361
golden cases and 2,901 extra cases. It included calls recorded from complete
`WaSSI()` runs on observed catchment forcing, 1,000 Latin-hypercube parameter
sets, edge cases (dry spells, zero PET, 500 and 1,500 mm months, parameters at
their range limits), daily and annual `inputScale`, and non-default
`ini.states`.

Results at the swap:

- Maximum difference over all golden cases: 9.1e-13 mm (monthly 2.3e-13,
  monthly + DailyStep 9.1e-13, daily/annual 0). Extra cases: ≤ 3.9e-12 mm.
- Bit-identical outputs: 2,168 of 2,361 golden cases and 2,855 of 2,900
  extra cases.
- Replaying ten archived catchment runs: all within 1e-9 mm; fitted outputs
  identical; 60 NSE/KGE/volume-bias values within 5.7e-12.

### Fixtures distributed with the package

All three fixtures in `inst/app/tests/fixtures/sacsma/` hold outputs of the
earlier engine on synthetic forcing only. Cases built on observed catchment
forcing are not distributed.

- `golden.rds`: 20 edge cases with no rainfall and seasonal synthetic PET, for
  ten parameter sets, each with both `DailyStep` values.
- `golden_extra.rds` (2,901 cases): regimes found by randomized comparison.
  These are primary overflow with daily rates and small LZFSM/LZFPM, heavy
  monthly rain, negative precipitation, and empty input.
- `known_residual.rds` (3 cases): see Residual differences.

`inst/app/tests/testthat/test-sacsma-engine.R` (run by `inst/app/tests/run_tests.R`) checks:

- differential: all 10 columns within 1e-10 mm on every golden and extra case,
  except the overflow cases listed in `overflow_changed_cases.csv`;
- invariants on synthetic forcing: water balance, storage bounds, no NaN,
  non-negative fluxes, no storage gain without rain.

## Reproduced rWaSSI behaviour at the 1.0.0 engine swap

Inferred from black-box output and reproduced. Items marked **(possible bug)**
are for the author to decide; no results were changed.

1. Storages start at capacity; `ini.states` is ignored. ADIMP, RIVA, SIDE and
   RSERV are 0.
2. Free-water depletion per increment is linear (`k * (1/ninc)`) instead of
   hydromad's `1 - (1 - k)^dinc`. With 30 increments, a monthly step drains
   `1 - (1 - k_daily)^30` of the store.
3. Monthly steps (`inputScale = "monthly"`, `DailyStep = FALSE`) multiply UZK,
   LZSK and LZPK by 30. Any other `inputScale` uses the rates as given, one
   step per input value, whatever `DailyStep` is.
4. Increments per step: `as.integer(30 + 0.2 * (uzfwc + twx) / 30)` in every
   mode. hydromad uses `1 + 0.2 * (uzfwc + twx)`.
5. When ET empties upper tension water (`uztwc <= 0`), no upper
   free-to-tension transfer is made in that step. hydromad still transfers
   unless free water is also exhausted.
6. Upper tension, upper free and lower tension water below 1e-5 mm are set to
   0 before rain is added. That water leaves the balance (at most 3e-5 mm per
   step).
7. **Corrected in 1.0.1.** Overflow from lower primary free water went to lower
   tension water and *also* to upper free water. If tension water then
   reaches capacity, only the part beyond capacity goes to upper free water.
   Otherwise the whole overflow is counted twice, which creates water (NWS
   and hydromad send it to lower tension water only). Upper free water can
   then exceed UZFWM until the next rain increment. This needs a full primary
   store while tension water has room, which monthly runs rarely produce: on
   the recorded catchment calls the per-step balance closes to 2e-12 mm. It is more common
   with daily rates and small LZFPM.
   When percolation was capped by the lower-zone deficiency, overflow and room
   are equal in exact arithmetic. The earlier engine's choice then depends on
   rounding (see Residual differences).
8. The primary/supplementary split uses
   `fracp = min(1, hpl * 2 * (1 - ratlp) / (2 - ratlp - ratls))`. The
   denominator must be evaluated in this form to match in numerically chaotic
   cases (tiny LZFSM with large percolation).
9. `DailyStep = TRUE` with monthly input runs 30 sub-steps of `prcp/30` and
   `pet/30` with daily rates; storages are reported at month end. The runoff
   accumulators are reset once per month, not per sub-step. As a result:
   - **(possible bug)** `WYInter` is multiplied by `(1 - pctim)` at the end of
     every sub-step, so earlier sub-steps are scaled down repeatedly. True
     pervious-area interflow is `sum(sif_j) * (1 - pctim)`.
   - **(possible bug)** `WaYldTot` includes only the last sub-step's
     impervious runoff (`prcp/30 * pctim`), not the month's.

   So the reported water balance does not close when `DailyStep = TRUE` and
   `pctim > 0`. Neither affects the normal `WaSSI()` monthly path, which uses
   `DailyStep = FALSE`.
10. `WaYldTot = max(0, impervious + WYSurface + WYInter + WYBase)` and
    `WYBase = min(WYBase, WaYldTot)`; both only act for negative precipitation.
11. `WYSurface` excludes impervious-area runoff; it is surface runoff from the
    pervious area only.
12. Zero-length input is an error. Missing or non-finite forcing errors as
    before. A list `par` now works (the earlier engine errored).

## Residual differences at the 1.0.0 engine swap

The engine is not bit-identical to the earlier one in every case. Some
increments in rare regimes differ by one unit in the last place. A small
heavy-rain, small-free-store share of monthly and daily cases shows this, as
do 3 of 91 calls from complete catchment runs (≤ 6e-14 mm). The exact operation causing it was not
found. It was narrowed to increments where the double count of item 7 and a
supplementary-store overflow occur together.

These differences matter in two ways:

- **Tie flips.** Through the tie in item 7, a last-bit difference can flip
  whether an overflow is double-counted. Of 20,000 random short sequences
  (biased to small LZFSM/LZFPM and heavy rain), 3 differed by more than
  1e-10 mm; these are stored in `known_residual.rds`:
  - monthly with a 1,379 mm month: `WYSurface`/`WaYldTot` differ by 2.8 mm;
  - `inputScale = "daily"`: 0.16 mm;
  - `inputScale = "daily"`: 2e-9 mm.

  No golden or replay case is affected.
- **Calibration paths.** Optimizers can amplify differences of 1e-13 mm. In
  a calibration timing script (not distributed), two of three BOBYQA starts reach the same optimum to
  8–9 digits. The third ends at KGE 0.948732 instead of 0.948736. A re-run
  calibration is therefore not guaranteed to reproduce archived multipliers
  digit for digit. Archived fitted parameters replay exactly.

## Performance

Calibration timing (12 catchment calls per evaluation, 3 BOBYQA starts × 100
evaluations, byte-compiled, fixed seed):

| Engine | Time |
|---|---|
| Earlier engine | 176.5 s (two runs: 176.6, 176.5) |
| New engine | 31.6–34.6 s |

The new engine is about 5.3× faster. Replaying ten archived catchment runs
drops from 46.1 s to 22.8 s.

## Release source

The R/Shiny app, synthetic-data generator, test fixtures and native sources
were selected from the author's earlier development history, which is not
public. This repository starts a new Git history at release 1.0.3. 1.0.1 applies the primary
free-water overflow correction in `inst/app/R/sacsma_engine.R`; 1.0.2 adds
public Shiny mode. Cite a release by its version and tag.

Each run's `Code_identity.txt` names the package version and, for GitHub
installs, the installed commit; `Code_hashes.csv` and `code/` keep the sources
used. The compiled Sacramento routines retain their contributor notices, and
the upstream hydromad fork and revision appear in DESCRIPTION. The synthetic
example is generated by `inst/app/scripts/generate_test_dataset.R`.

`R CMD check` notes that the declared Imports are not imported in NAMESPACE.
They are loaded by the packaged Shiny app in `inst/app`, and are declared so
that installers and deployment manifests include them.
