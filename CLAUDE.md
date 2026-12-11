# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is
The Policy Rules Database (PRD) from the Federal Reserve Bank of Atlanta is a batch microsimulation engine written in R (no package structure — plain scripts sourced in order). It encodes eligibility and benefit rules for federal and state public assistance programs, taxes, and tax credits. Given a household specification, geography, policy year, income range, and program switches, it computes expenses, benefits, taxes, after-tax income, and net resources. Program details and algorithms are in `PRD Technical Manual - 07-12-2024.pdf`. Planned parameter refresh dates (FPL, SNAP COLA/SUA, SMI, taxes, etc.) are in `PRD_Update_Schedule.md`.

A detailed, code-verified map of the architecture, data flow, column contracts, and a change-impact table lives in `ARCHITECTURE.md`. Read it before making non-trivial changes. It is not auto-maintained, so treat it as a snapshot, and update it when you change call order, YAML wiring, parameter bundle schemas, or output columns.

## Running
There is no build or lint step. The working directory must be the repo root, because paths are built from `getwd()`.

    Rscript applyBenefitsCalculator.R        # local R is at C:\Program Files\R\R-4.5.2\bin\x64\Rscript.exe

- Inputs come from `projects/<PROJECT>.yml`. `PROJECT` is set in `applyBenefitsCalculator.R` and defaults to `"TEST"`. For your own scenario, copy `TEST.yml` and change `PROJECT`.
- The final `write.csv(... output/results_<PROJECT>.csv)` line is commented out. Uncomment it, or inspect the data frame interactively.
- `libraries.R` installs any missing packages and loads many of them, including shiny and plotly. `pivottabler`, `ggiraph`, and `here` are loaded but not auto-installed. It deliberately loads `plyr` **before** `dplyr`, so dplyr verbs win. Keep that order.

There is no test suite. The SNAP testthat files were removed from `main` in 0910807, and `.github/workflows/test.yml` is stale (it expects `tests/BenefitsCalculator_Unittest.R` and `tests/run_tests.R`, which don't exist). Do not assume tests exist or try to run them. To check a change, run the pipeline on targeted households: eval `applyBenefitsCalculator.R` without `rm(list=ls())`, override `inputs`, and compare against the previous commit.

## Architecture
**Parameters are data, not code.** Rules live in binary `.rdata` files in `prd_parameters/`. They are loaded into the global env as data.frames, and functions refer to them by name, so object names and schemas are an implicit API:
- `benefit.parameters.rdata` has one object per program: `snapData`, `tanfData`, `ssiData`, `ssdiData`, `wicData`, `section8Data`, `medicaidData`, `acaData`, `headstartData`, `preKData`, `schoolmealData`, `fed/state{inctax,eitc,ctc,cdctc}Data`, `ficataxData`, and per-state `ccdfData_XX`.
- `expenses.rdata` holds ALICE / cost-of-living expense tables (`exp.*Data*`).
- `tables.rdata` holds crosswalks: `table.countypop`, `table.msamap`, `table.fpl`, `table.smi`, etc.
- `parameters.defaults.rdata` holds `parameters.defaults`.

The source spreadsheets and scripts that generate these files are outside this repo, in the Dropbox BED folder (see "Upstream" below). Parameter-only updates, such as the SNAP COLA, TN SNAP, or IA tax fixes, are committed as a replaced `.rdata` with no code diff. To inspect or edit one, `load()` it, change the data.frame, then `save()` **every** object that was in the file. The root-level `benefit.parameters.rdata` is a stale copy (Feb 2026), and the calculator only reads `prd_parameters/`.

**Rule-year pattern.** Program tables are keyed by `ruleYear` + `stateFIPS` (+ `famsize`, etc.). Each `function.<program>Benefit(data)` starts by copying the latest available `ruleYear` forward to any future years requested. It then `left_join`s the table onto `data` and computes the benefit with vectorized base-R / matrixStats (`rowMaxs`, `rowMins`). State-specific exceptions are hard-coded by `stateFIPS` inside the function. One example is the NY/NH SNAP gross-income rules in `function.snapBenefit`. New rules are typically added as rows for a new `ruleYear` in the `.rdata`. Change code only when the rule's *structure* changes.

**Common join keys** across parameter lookups: time (`ruleYear`/`Year`), geography (`stateFIPS`, `stateName`, `stateAbbrev`, `stcountyfips2010`, `countyortownName`, `AKorHI`), household (`famsize`, `numadults`, `numkids`, `numkidsInCare`), and tax status (`FilingStatus`, qualifying-child count). Changing any of these ripples repository-wide.

**Pipeline** (`applyBenefitsCalculator.R`):
1. `function.createData(inputs)` (BenefitsCalculator_functions.R) uses `expand.grid` to build one row per income step × location × household combination. Multi-valued YAML fields are crossed, not paired. It then calls `function.InitialTransformations`, which joins county/MSA data and derives `famsize`, `numkids`, `income1..6`, and `totalassets`.
2. `BenefitsCalculator.ALICEExpenses` attaches default expenses from expense_functions.R.
3. Program blocks run **in this order, because later ones consume earlier outputs**: `OtherBenefits` (SSDI → TANF → SSI) → `Childcare` (Head Start, PreK, CCDF) → `Healthcare` (Medicaid, ACA) → `FoodandHousing` (Section 8/RAP/FRSP, SNAP, school meals, WIC) → `TaxesandTaxCredits`. Example: SNAP counts `value.tanf`, `value.ssi`, and `value.ssdi` as income and uses `netexp.childcare` and `netexp.rentormortgage` set by earlier blocks; CDCTC uses `netexp.childcare`. See "Ordering invariants" in `ARCHITECTURE.md` before reordering blocks.
4. `function.createVars` computes totals such as `NetResources` and `AfterTaxIncome`.

Each block takes `APPLY_*` switches. When a switch is FALSE, the block sets that program's `value.*` (and related `netexp.*`) to 0 rather than skipping it.

**Household schema:** up to 12 members via repeated numbered columns (`agePerson1`...`agePerson12`, etc.), not a person table. Ages 19+ count as adults, 18 and under as children. Earned income is split equally across adults for individual disability calcs.

**Where code lives:**
- `functions/benefits_functions.R` has the per-program calculators (`function.snapBenefit`, `function.fedctc`, `function.stateinctax`, …).
- `functions/TANF.R` and `functions/CCDF.R` hold very large state-by-state implementations, each exposed as one top-level function (`function.tanfBenefit`, `function.CCDFcopay`).
- `functions/BenefitsCalculator_functions.R` holds scenario construction, the block orchestration, take-up and "net expense" logic.
- `functions/expense_functions.R` assigns ALICE baseline expenses, driven by the `budget.ALICE` setting.

**CCDF.R specifics:**
- Shared helpers at the top: `function.CCDFbinCopay` (copay lookup over a variable number of `BinNMax` bins) and `function.CCDFjoinByYear` (joins a state sheet when a key such as `numkidsInCare` or `countyortownName` is present in some rule years and NA in others).
- A frozen `if(FALSE){ if(min(data$ruleYear)==2026){ ... } }` block near the end holds the 2026 rules for when the live `>=2026` block moves to 2027. Mirror any live-block edit into it.

**Output conventions:** `value.<program>` is the annual benefit, `exp.*` is the gross expense, and `netexp.*` is the expense after benefits. Amounts are annual. Parameter tables often store monthly values, which is why the code multiplies by 12.

## Upstream: the Dropbox "Benefits & Expenses Database" (BED)
This repo is only the engine. The rules, raw data, and the scripts that build the `.rdata` live in a Dropbox folder, `…/InternalFR_Alex_Ruder/WorkForceDevProj/Documentation/Benefits & Expenses Database/` (BED). The absolute path for this machine is in `CLAUDE.local.md`. Flow:

    Rules.<Program>/*.xlsx  ─┐
    Data.*/ , Tables/       ─┴─> BED/programs/create auxiliary files/create_*.R ─> prd_parameters/*.rdata ─> (this repo) functions/*.R

**Which copy is authoritative:**
- Rules workbooks, update instructions, raw data, and the `create_*.R` builders: BED. The repo has none of them.
- Engine code (`functions/`, `applyBenefitsCalculator.R`, `projects/`): this repo. BED's own `programs/functions/` is an old divergent copy. Don't edit or trust it.
- `.rdata`: built in BED. `create_benefit_parameters.R` ends with `save.image()` to the repo's `prd_parameters/` as well as BED's. It saves the whole workspace, which is why a hand patch must re-save every object.
- Stale or ignorable in BED: `programs/prd_parameters_excel/` (old workbook copies), `Rules.CCDF_old`, `*conflicted copy*`, `DELETE`/`archive`/`old` folders, `PRD Dashboard` and `tests` under BED `programs/`.

**Builder → source map** (`create auxiliary files/`):
| Builder | Reads | Writes |
|---|---|---|
| `create_benefit_parameters.R` | `Rules.<Program>/<Program>.xlsx`, one folder per program: SNAP, WIC, SSDI, SSI, SSP, LIHEAP, TANF, CCDF (also `providercost.NV/VT`), headStart, schoolMeals, PreK, section8, Medicaid, ACA, empSponHealthIns, fedIncomeTax, stateIncomeTax, federalEITC/stateEITC, federalCTC/stateCTC, federalCDCTC/stateCDCTC, FICA | `benefit.parameters.rdata` |
| `create_expense_data_ALICE.R` | `Data.ALICE/` | `expenses.rdata` |
| `create_eligibility_tables.and.crosswalks.R` | `Tables/Tables.xlsx` (FPL, SMI, FIPS crosswalks) | `tables.rdata` |
| `create_default_parameters.R` | (constants) | `parameters.defaults.rdata` |

Other `Data.*` folders (`EEE`, `FPL`, `KFF`, `MEPS`, `USDA`, `UW`, `childAware`, `childcareMarketRateSurveys`, `statePaymentRates`) are raw inputs for expense and child-care cost tables.

**Rules folders:** each has an `Update(ing) Instructions.txt` or an `Update/` folder with the annual procedure. SNAP is Stata `.do` driven, stateIncomeTax uses R `Update20XX.R`, and CCDF uses rules workbooks plus a generic R builder. `Rules.SNAP/CLAUDE.md` and `Rules.CCDF/CLAUDE.md` exist, so read them before touching those folders. Builder paths are hardcoded per user (`setwd(...)`, `dir.benefitsexpenses`).

**Hand patches:** a parameter edit made only in this repo's `.rdata` (e.g. SNAP COLA, TN SNAP, IA tax, the KY/TX/VT/VA CCDF patch) is overwritten the next time someone rebuilds from BED, unless the matching Rules workbook is updated too. When patching, say so and list which BED workbook needs the same change.

## Gotchas
- `BenefitsCalculator.OtherBenefits(data, APPLY_TANF, APPLY_SSDI, APPLY_SSI)` takes its switches in a different order from the call in `applyBenefitsCalculator.R`, which passes `(…, APPLY_TANF, APPLY_SSI, APPLY_SSDI)` positionally. Use named arguments when calling it.
- `APPLY_TAXES` is read from YAML but never passed into `BenefitsCalculator.TaxesandTaxCredits` (which defaults to `TRUE`).
- Several child-care YAML switches (`contelig.*`, `*_ftorpt`) are parsed but not passed into `BenefitsCalculator.Childcare`, so function defaults apply instead. Baseline child-care expenses hard-code summer care to `"PT"`.
- `Year` in YAML is unused by scenario construction. `function.createData()` always sets `Year = ruleYear`.
- Rule functions are inconsistent about using `0` vs `NA` for "ineligible"/"not applicable". Check the specific function rather than assuming.
- `applyBenefitsCalculator.R` begins with `rm(list=ls())`.
- Downstream CLIFF tools and the PRD Dashboard reuse these functions (hence `function.createVars.CLIFF` and `CareerMAP` args). Keep function signatures and column names stable.
