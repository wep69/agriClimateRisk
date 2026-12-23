> **Historical document (banner added 2026-12-23, Fase 4).** This file
> records the 1.0.0 source snapshot, whose runtime validation had not
> run at the time ("NOT RUN" below) and which was never tagged or
> submitted to CRAN (the public repository still carries that
> snapshot; version 1.2.0 publication is pending its own gate).
> Statements below about a frozen/stable
> 1.0.0, static-audit PASS, example/vignette counts and hash seals
> describe that snapshot only and are superseded by
> `RELEASE_STATUS.md` (version 1.2.0, final version closed
> 2026-12-23, publication pending its own gate; Fases 1-4
> validated by execution) and by `NEWS.md` /
> `inst/REFERENCE_NOTES.md` in the installed package. Kept in the
> repository as history; excluded from the built tarball.

# 1.0.0 consolidation status

The implementation plan below is now represented in the 1.0.0 source tree. No new analysis family is introduced at 1.0.0. The release freezes the public API, consolidates manifests/documentation, and prepares final local runtime validation on the exact `R CMD build` tarball.

# `agriClimateRisk`
## Formal implementation specification, API contracts, S7/S3 architecture, algorithms, tests and release roadmap

**Specification date:** 2026-08-31  
**Target language:** R  
**Python:** optional interoperability and numerical cross-checks only  
**Planned development range:** 0.1.0 to 1.0.0  
**Status:** implementation specification, not runtime validation  
**Scientific identity:** probabilistic, auditable, multi-hazard agroclimatic risk conditioned on crop, cultivar, phenological stage, sowing decision and climate scenario.

---

## 1. Purpose

`agriClimateRisk` will translate meteorological and climate information into agronomically meaningful risk without confusing a climate index with crop risk.

The central chain is:

```text
weather / climate
    -> indicator
    -> hazard occurrence and severity
    -> crop-stage vulnerability
    -> probability and uncertainty
    -> sowing/cultivar/spatial/scenario decision
```

The package must preserve the original weather provenance, units, calendar, threshold definitions, crop/cultivar parameters, backend, versions, random seeds, automatic routing decisions and uncertainty settings.

The package must not become:

- another general climate-index catalogue;
- a replacement for APSIM, DSSAT, WOFOST, PCSE or AquaCrop;
- a universal plant-disease simulator;
- a mechanistic lodging model when the required plant/soil/aerodynamic inputs are absent;
- an unofficial reproduction of ZARC.

The implementation follows the Scientific Package Builder principles: R-first API, optional external engines, three pedagogically distinct examples per export, frozen datasets, numerical/golden tests, long non-overlapping vignettes and formal validation on the exact final tarball.

---

## 2. Decision on S7 versus S3

### 2.1 Recommendation

Adopt a **hybrid S7 + S3 architecture**.

S7 0.2.2 is available on CRAN and provides formal class definitions, typed properties, validators, generics and compatibility with existing S3 classes. However, its official documentation still describes S7 as relatively experimental. For `agriClimateRisk`, S7 should therefore be used selectively where formal scientific contracts are most valuable, while large tabular/spatial/result objects should remain S3-compatible and friendly to `data.frame`, `tibble`, `sf` and `terra`.

### 2.2 Objects recommended for S7

Use S7 for small, semantically rich specification objects:

```text
AcrCrop
AcrHazard
AcrPlan
AcrScenarioSpec
```

Optional internal S7 classes:

```text
AcrStageSpec
AcrVulnerability
AcrBackendSpec
```

These classes benefit from formal property validation because an invalid crop, hazard or scenario definition can invalidate every downstream result.

### 2.3 Objects recommended for S3

Use S3 wrappers for data/result objects:

```text
acr_weather
acr_qc
acr_index
acr_balance
acr_stage
acr_event
acr_completion
acr_risk
acr_compound
acr_uncertainty
acr_sowing
acr_comparison
acr_map
acr_scenario
acr_zarc
acr_workflow
acr_report
acr_capabilities
acr_doctor
```

These objects can contain tibbles, `sf` objects, `SpatRaster` objects, matrices and metadata lists.

### 2.4 Why not S7 everywhere

1. `terra`, `sf`, `tibble`, `data.frame`, model objects and many climate packages are already built around S3/S4 conventions.
2. Large data objects should be easy to subset, map, join and serialize.
3. The central benefit of S7 is strongest for **formal scientific specifications**, not for every returned table.
4. Restricting S7 to four public domain objects reduces migration risk if the S7 API evolves.
5. The public constructors remain stable even if the internal object system changes later.

### 2.5 S7 dependency policy

Proposed `DESCRIPTION`:

```text
Imports:
    S7 (>= 0.2.2),
    cli,
    rlang,
    vctrs,
    tibble
```

`S7` is a core dependency only because `AcrCrop`, `AcrHazard`, `AcrPlan` and `AcrScenarioSpec` are part of the public contract.

---

## 3. Package-level API conventions

### 3.1 Public constructors and verbs

Constructors:

```r
climaterisk_weather()
climaterisk_crop()
climaterisk_hazard()
climaterisk_plan()
```

Analytical verbs:

```r
climaterisk_qc()
climaterisk_indices()
climaterisk_balance()
climaterisk_stage()
climaterisk_extremes()
climaterisk_probability()
climaterisk_completion()
climaterisk_compound()
climaterisk_uncertainty()
climaterisk_sowing()
climaterisk_compare()
climaterisk_map()
climaterisk_scenario()
climaterisk_zarc()
```

Integration and audit:

```r
climaterisk_workflow()
climaterisk_report()
climaterisk_capabilities()
climaterisk_doctor()
```

### 3.2 Common argument conventions

Across functions:

```text
x              primary object
crop           AcrCrop
hazard         AcrHazard or list of AcrHazard
backend        "auto" or explicit backend
strict         whether scientific/data violations stop execution
na_policy      explicit missing-data policy
seed           reproducibility seed
...            backend-specific arguments only when documented
```

Automatic routing must always be retained in output metadata.

### 3.3 Common metadata fields

Every analytical result should preserve, when applicable:

```text
package_version
function
timestamp
input_hash
source
calendar
time_zone
units
crop_id
cultivar
phenology_tier
hazard_id
thresholds
backend
backend_version
na_policy
seed
scenario
warnings
validation_tier
```

---

## 4. Formal object contracts

### 4.1 `AcrCrop` S7 class

Conceptual class:

```r
AcrCrop <- S7::new_class(
  "AcrCrop",
  properties = list(
    crop_id = S7::class_character,
    name = S7::class_character,
    cultivar = S7::class_character,
    stages = S7::class_list,
    thermal = S7::class_list,
    photoperiod = S7::class_list,
    vernalization = S7::class_list,
    chill = S7::class_list,
    water = S7::class_list,
    vulnerability = S7::class_list,
    source = S7::class_character,
    metadata = S7::class_list
  ),
  validator = function(self) {
    problems <- character()
    if (length(self@crop_id) != 1L || !nzchar(self@crop_id))
      problems <- c(problems, "@crop_id must be one non-empty string")
    if (!length(self@stages))
      problems <- c(problems, "@stages must define at least one stage")
    problems
  }
)
```

Required stage fields:

```text
stage_id
label
order
start_rule
end_rule
thermal_start
thermal_end
susceptibility metadata
```

### 4.2 `AcrHazard` S7 class

```r
AcrHazard <- S7::new_class(
  "AcrHazard",
  properties = list(
    hazard_id = S7::class_character,
    type = S7::class_character,
    variable = S7::class_character,
    direction = S7::class_character,
    threshold = S7::class_any,
    duration = S7::class_integer,
    aggregation = S7::class_character,
    parameters = S7::class_list,
    vulnerability = S7::class_list,
    reference = S7::class_character,
    metadata = S7::class_list
  )
)
```

Allowed initial hazard types:

```text
heat
frost
dry_spell
water_deficit
water_excess
harvest_rain
lodging_proxy
disease_favorable
custom
```

### 4.3 `AcrPlan` S7 class

`AcrPlan` is an immutable analysis specification containing references/specifications, not precomputed results.

Core properties:

```text
weather
crop
hazards
sowing_dates
locations
years_members
scenario_spec
uncertainty_spec
backend_policy
seed
strict
metadata
```

### 4.4 `AcrScenarioSpec` S7 class

Introduced in 0.6.0.

Core properties:

```text
baseline_period
future_period
scenario_id
gcm
member
ssp
calendar
bias_adjustment
training_period
spatial_resolution
provenance
```

### 4.5 S3 constructor pattern

All S3 result classes should be created through internal constructors such as:

```r
new_acr_weather()
new_acr_index()
new_acr_stage()
new_acr_event()
new_acr_risk()
```

and validated by:

```r
validate_acr_weather()
validate_acr_stage()
validate_acr_event()
```

Never create public result classes through raw `structure()` calls scattered across analysis functions.

---

## 5. Core mathematical definitions

### 5.1 Growing degree days

Simple daily thermal time:

\[
GDD_d = \max\left(0,\frac{T_{\max,d}+T_{\min,d}}{2}-T_b\right)
\]

With an upper cap \(T_u\):

\[
GDD_d = \max\left(0,\frac{\min(T_{\max,d},T_u)+\min(T_{\min,d},T_u)}{2}-T_b\right)
\]

Alternative single/double sine methods may be added later but must be named explicitly.

### 5.2 Stage accumulation

For crop stage \(s\):

\[
TT_t = \sum_{d=d_0}^{t}GDD_d
\]

Stage boundaries are reached when accumulated thermal time crosses cultivar-specific thresholds.

### 5.3 Threshold hazard severity

For heat with critical temperature \(T_c\):

\[
H_{\mathrm{heat}} = \sum_d \max(T_{\max,d}-T_c, 0)
\]

For frost:

\[
H_{\mathrm{frost}} = \sum_d \max(T_c-T_{\min,d}, 0)
\]

Occurrence and severity must be returned separately.

### 5.4 Root-zone water balance

FAO-56 style depletion:

\[
D_{r,i} = D_{r,i-1} - (P_i-RO_i) - I_i - CR_i + ET_{c,i} + DP_i
\]

with:

\[
ET_{c,i}=K_{c,i}ET_{0,i}
\]

and bounds:

\[
0 \le D_{r,i} \le TAW_i
\]

where:

\[
TAW = 1000(\theta_{FC}-\theta_{WP})Z_r,\qquad RAW=p\,TAW
\]

Stress is distinguished from meteorological drought.

### 5.5 Event probability

For \(k\) events in \(n\) valid years or ensemble members:

\[
\hat{p} = \frac{k}{n}
\]

The default uncertainty interval is Wilson for a binomial occurrence probability. Bayesian beta intervals may be requested explicitly.

### 5.6 Vulnerability-adjusted risk

For hazard severity \(Z\) and a stage-specific vulnerability function \(v_s(Z)\):

\[
R_s = E[v_s(Z)\mid s]
\]

The package must additionally return:

- event probability;
- severity distribution;
- vulnerability function;
- vulnerability-adjusted expectation.

No hidden multiplication of unrelated scores is allowed.

### 5.7 Compound hazards

For concurrent hazards \(A\) and \(B\):

\[
P(A\cap B)
\]

For sequential hazards:

\[
P(B_{t+\Delta}\mid A_t)
\]

If a copula is explicitly requested:

\[
P(A\le a,B\le b)=C(F_A(a),F_B(b);\theta)
\]

Copula use is optional and never the default for simple event logic.

### 5.8 Cycle completion

For sowing date \(d\), cultivar \(c\) and year/member \(y\):

\[
C_{y}(d,c)=I\{TT_y(d,c)\ge TT_{\mathrm{maturity},c}
\text{ before deadline}\}
\]

Then:

\[
P_{\mathrm{complete}}(d,c)=\frac{1}{n}\sum_y C_y(d,c)
\]

### 5.9 Pareto-efficient sowing dates

A date is Pareto-efficient if no other candidate sowing date is no worse in every selected risk metric and strictly better in at least one metric.

The package must not create a single weighted score unless the user supplies weights.

---

## 6. Version map

| Version | Public API introduced |
|---|---|
| 0.1.0 | `climaterisk_weather`, `climaterisk_qc`, `climaterisk_crop`, `climaterisk_plan`, `climaterisk_indices`, `climaterisk_stage`, `climaterisk_capabilities`, `climaterisk_doctor` |
| 0.2.0 | `climaterisk_hazard`, `climaterisk_balance`, `climaterisk_extremes`, `climaterisk_probability` |
| 0.3.0 | `climaterisk_completion`, `climaterisk_sowing`, `climaterisk_compare` |
| 0.4.0 | `climaterisk_compound`, `climaterisk_uncertainty` |
| 0.5.0 | `climaterisk_map`, `climaterisk_zarc` |
| 0.6.0 | `climaterisk_scenario` |
| 0.7.0 | crop-model adapters, no required new top-level export |
| 0.8.0 | forecast validation adapters, no required new top-level export |
| 0.9.0 | `climaterisk_workflow`, `climaterisk_report` |
| 1.0.0 | API freeze, quantitative validation and consolidated release |

---

## 7. Function-by-function implementation specification

### 7.1 `climaterisk_weather()`

**Introduced:** 0.1.0  
**R file:** `R/weather.R`  
**Primary unit-test file:** `tests/testthat/test-weather.R`

**Signature**

```r
climaterisk_weather(
  data,
  date = "date",
  station = NULL,
  lon = NULL,
  lat = NULL,
  variables = NULL,
  units = NULL,
  calendar = c("gregorian", "noleap", "365_day", "360_day"),
  tz = "UTC",
  source = "user",
  metadata = list(),
  strict = TRUE
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `data` | Weather data as `data.frame`/`tibble`, `sf`, or time-enabled `SpatRaster`. |
| `date` | Name of date/datetime field for tabular inputs. |
| `station` | Optional station/site identifier field or scalar ID. |
| `lon, lat` | Optional longitude/latitude fields or scalar coordinates when geometry is not already supplied. |
| `variables` | Named mapping from canonical names (`tmin`, `tmax`, `precip`, etc.) to source variables. |
| `units` | Named unit declarations; missing units are an error in strict mode when they cannot be inferred safely. |
| `calendar` | Calendar used by the time axis. |
| `tz` | Time zone for sub-daily timestamps. |
| `source` | Human-readable source identifier. |
| `metadata` | Additional provenance metadata. |
| `strict` | Stop on invalid scientific/data contracts when `TRUE`. |

**Input classes:** `data.frame`/`tibble`, `sf`, or time-enabled `terra::SpatRaster`; column/variable mapping and optional spatial metadata.

**Output class:** S3 `acr_weather` containing standardized data, schema, units, temporal/spatial metadata and provenance.

**Minimum output contents:** `data`, `schema`, `units`, `time`, `space`, `provenance`, `hash`.

**Required validations:** Date/time must parse; duplicate timestamps are flagged; precipitation cannot be negative; declared units must be convertible; spatial coordinates must be valid; required variables must be uniquely mapped; `Tmin <= Tmax` where both exist; calendar must be supported; no imputation occurs here.

**Backends:** Native core. Optional import adapters in separate files for AgERA5/NASA POWER/CHIRPS/NetCDF. Online retrieval remains Suggests-only.

**Algorithm/equation contract:** Normalize names and types, attach units/provenance, preserve original variables, create deterministic weather schema and hash. Do not alter observations except safe type/unit conversion.

**Three agronomic examples**

1. `acr_demo_tropical`: construct daily maize weather from a tropical station.
2. `acr_demo_frost`: construct southern Brazil wheat weather retaining minimum-temperature provenance.
3. `acr_demo_grid`: construct a small gridded weather cube for spatial risk examples.

**Unit-test requirements:** Known unit conversion; leap-day preservation; 360-day calendar fixture; invalid negative rainfall; duplicated timestamp; mismatched Tmin/Tmax; stable hash; `sf` coordinate retention; `SpatRaster` time-axis retention.

### 7.2 `climaterisk_qc()`

**Introduced:** 0.1.0  
**R file:** `R/qc.R`  
**Primary unit-test file:** `tests/testthat/test-qc.R`

**Signature**

```r
climaterisk_qc(
  x,
  checks = c("duplicates", "bounds", "consistency", "missing",
             "flatline", "jumps", "units", "resolution"),
  limits = NULL,
  max_gap = NULL,
  action = c("flag", "error", "repair"),
  impute = c("none", "linear", "climatology", "backend"),
  backend = "native",
  strict = TRUE,
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | `acr_weather` object. |
| `checks` | QC rules to execute. |
| `limits` | Optional user-supplied variable limits overriding package defaults with provenance. |
| `max_gap` | Maximum missing-run length used by gap diagnostics/repair eligibility. |
| `action` | Flag only, stop on violations, or explicitly repair. |
| `impute` | Imputation strategy; `none` by default. |
| `backend` | QC/imputation engine when an optional method is requested. |
| `strict` | Controls stop versus warning for non-repairable violations. |
| `...` | Documented backend-specific options. |

**Input classes:** `acr_weather`.

**Output class:** S3 `acr_qc` with QC table, flags, summary, and optionally an explicitly repaired `acr_weather`.

**Minimum output contents:** `data`, `flags`, `summary`, `repairs`, `settings`, `provenance`.

**Required validations:** `action='repair'` requires explicit imputation method; imputed values must be flagged; variable-specific physical limits are checked; resolution requirements are compared against requested downstream hazards; missing-run lengths are reported.

**Backends:** Native default. Optional imputation backend only when explicitly requested.

**Algorithm/equation contract:** Run non-destructive QC first. Repair is a second explicit branch. Preserve original value, corrected value, QC code and method.

**Three agronomic examples**

1. Detect a 5-day missing Tmax run in maize weather before heat-risk analysis.
2. Flag RH values above 100% in an hourly soybean disease-favorable dataset.
3. Repair a short temperature gap in an apple chilling example using an explicitly declared method.

**Unit-test requirements:** All QC codes deterministic; no silent repair; exact missing-run detection; physical-range checks; consistency rules; warning/error behavior; repair metadata and original values retained.

### 7.3 `climaterisk_crop()`

**Introduced:** 0.1.0  
**R file:** `R/crop.R`  
**Primary unit-test file:** `tests/testthat/test-crop.R`

**Signature**

```r
climaterisk_crop(
  name,
  cultivar = NA_character_,
  crop_id = NULL,
  stages,
  thermal = list(),
  photoperiod = list(),
  vernalization = list(),
  chill = list(),
  water = list(),
  vulnerability = list(),
  source = NA_character_,
  metadata = list(),
  validate = TRUE
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `name` | Crop common/scientific label. |
| `cultivar` | Cultivar/genotype label. |
| `crop_id` | Stable identifier; generated only if absent. |
| `stages` | Ordered stage specification. |
| `thermal` | Base/upper temperatures and thermal requirements. |
| `photoperiod` | Optional photoperiod response specification. |
| `vernalization` | Optional vernalization specification. |
| `chill` | Optional chilling requirement specification. |
| `water` | Crop/root/Kc/water-depletion parameters where available. |
| `vulnerability` | Stage-specific vulnerability definitions. |
| `source` | Reference/provenance for crop parameters. |
| `metadata` | Additional crop metadata. |
| `validate` | Run formal class validation. |

**Input classes:** Named crop/cultivar parameters and stage specifications.

**Output class:** S7 `AcrCrop`.

**Minimum output contents:** S7 properties defined in Section 4.1.

**Required validations:** Unique ordered stage IDs; non-decreasing thermal boundaries; base temperature below upper temperature; positive cycle thermal requirement; vulnerability values/rules mapped only to known stages; required source/reference metadata when using literature parameters.

**Backends:** No backend. Pure domain object.

**Algorithm/equation contract:** Formal construction and validation only. Crop objects must be serializable and versionable.

**Three agronomic examples**

1. Create an early-cycle maize cultivar with emergence, vegetative, flowering, grain filling and maturity thresholds.
2. Create common bean with high flowering-stage heat sensitivity.
3. Create apple with chill requirement plus heat accumulation for budbreak.

**Unit-test requirements:** S7 property type rejection; invalid stage order; duplicate stage ID; negative thermal requirement; stage vulnerability referencing unknown stage; round-trip serialization.

### 7.4 `climaterisk_plan()`

**Introduced:** 0.1.0  
**R file:** `R/plan.R`  
**Primary unit-test file:** `tests/testthat/test-plan.R`

**Signature**

```r
climaterisk_plan(
  weather,
  crop = NULL,
  hazards = list(),
  sowing_dates = NULL,
  locations = NULL,
  years_members = NULL,
  scenario = NULL,
  uncertainty = NULL,
  backend = "auto",
  seed = NULL,
  strict = TRUE,
  metadata = list()
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `weather` | `acr_weather` input. |
| `crop` | Optional `AcrCrop`. |
| `hazards` | List of zero or more `AcrHazard` objects. |
| `sowing_dates` | Candidate dates for sowing analyses. |
| `locations` | Optional subset/location specification. |
| `years_members` | Historical years or ensemble members to include. |
| `scenario` | Optional `AcrScenarioSpec` or scenario descriptor. |
| `uncertainty` | Uncertainty configuration. |
| `backend` | Automatic or explicit backend policy. |
| `seed` | Seed for stochastic downstream steps. |
| `strict` | Whether incompatible planned capabilities stop construction. |
| `metadata` | Plan-level provenance. |

**Input classes:** `acr_weather`, optional `AcrCrop`, list of `AcrHazard`, candidate dates and analysis settings.

**Output class:** S7 `AcrPlan`.

**Minimum output contents:** S7 properties defined in Section 4.3 plus plan hash/capability audit.

**Required validations:** All supplied hazard requirements must be satisfiable by weather variables or explicitly marked pending; sowing dates must lie within intended seasons; crop/hazard stages must be compatible; seed integer if stochastic steps are requested.

**Backends:** No computation backend; capability registry validates planned routes.

**Algorithm/equation contract:** Create a frozen analysis recipe and capability graph. No expensive analysis is executed.

**Three agronomic examples**

1. Plan historical maize heat and dry-spell risk across 20 sowing dates.
2. Plan apple chill and late-frost analysis without sowing dates.
3. Plan multi-location soybean scenario analysis with future climate members.

**Unit-test requirements:** Deterministic plan hash; missing capability reported; incompatible crop/hazard stage rejected; seed validation; plan serialization; no analysis side effects.

### 7.5 `climaterisk_indices()`

**Introduced:** 0.1.0  
**R file:** `R/indices.R`  
**Primary unit-test file:** `tests/testthat/test-indices.R`

**Signature**

```r
climaterisk_indices(
  x,
  indices = c("gdd"),
  crop = NULL,
  stage = NULL,
  by = c("day", "stage", "season", "year"),
  method = list(),
  backend = c("auto", "native", "chillR", "SPEI", "climatrends"),
  na_policy = c("propagate", "threshold", "omit"),
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Weather/QC input. |
| `indices` | Registered index IDs. |
| `crop` | Optional crop definition needed by crop-specific indices. |
| `stage` | Optional stage result or stage filter. |
| `by` | Aggregation unit. |
| `method` | Named method parameters by index. |
| `backend` | Automatic or explicit engine. |
| `na_policy` | Missing-data behavior. |
| `...` | Backend-specific options. |

**Input classes:** `acr_weather` or `acr_qc`; optional `AcrCrop`/`acr_stage`.

**Output class:** S3 `acr_index` with long-format values, definitions, units and backend metadata.

**Minimum output contents:** `values`, `definitions`, `grouping`, `units`, `backend`, `diagnostics`.

**Required validations:** Each index declares required variables and minimum temporal resolution; base/upper temperatures validated; missing-data fraction reported; no index produced when the requested resolution is scientifically inadequate.

**Backends:** Native GDD/rain/run summaries; optional `chillR` for chilling; `SPEI` for SPI/SPEI; selected `climatrends` adapters; Python only for golden tests or opt-in backends.

**Algorithm/equation contract:** Registry-driven index calculation. Every index has an ID, formula, requirements, output units, validation tier and backend mapping.

**Three agronomic examples**

1. Daily and stage-specific GDD for maize.
2. Chill portions for apple using `chillR` backend.
3. Seasonal SPEI for semi-arid bean as meteorological drought, explicitly distinct from root-zone stress.

**Unit-test requirements:** Hand-computed GDD; upper-cap behavior; missing policy; benchmark against `chillR`; benchmark against `SPEI`; unit invariance after Celsius/Kelvin conversion; grouping boundaries.

### 7.6 `climaterisk_stage()`

**Introduced:** 0.1.0  
**R file:** `R/stage.R`  
**Primary unit-test file:** `tests/testthat/test-stage.R`

**Signature**

```r
climaterisk_stage(
  x,
  crop,
  sowing_date,
  method = c("auto", "thermal_time", "thermal_photoperiod", "external"),
  external = NULL,
  allow_incomplete = TRUE,
  return_daily = FALSE,
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Weather input. |
| `crop` | `AcrCrop` definition. |
| `sowing_date` | One or more candidate sowing/initial dates. |
| `method` | Phenology tier/method. |
| `external` | External model stage table/object for Tier C. |
| `allow_incomplete` | Retain incomplete cycles instead of stopping. |
| `return_daily` | Also return daily development trajectory. |
| `...` | Method-specific options. |

**Input classes:** `acr_weather`, `AcrCrop`, one or more sowing dates; optional external crop-model stage output.

**Output class:** S3 `acr_stage` with stage start/end dates, accumulated thermal time, completion flags and phenology tier.

**Minimum output contents:** `stages`, optional `daily`, `completion`, `phenology_tier`, `diagnostics`.

**Required validations:** Continuous weather coverage from sowing until maturity/deadline; stage thresholds ordered; external stage names mapped explicitly; incomplete cycles retained as incomplete rather than silently dropped.

**Backends:** Native Tier A; native/extension Tier B; Tier C adapters for WOFOST/APSIM/DSSAT/PCSE/AquaCrop introduced later.

**Algorithm/equation contract:** Accumulate daily development units from sowing; identify first crossing of stage thresholds; retain yearly/member-specific stage windows.

**Three agronomic examples**

1. Map flowering dates for an early maize cultivar across historical years.
2. Compare bean phenology for two candidate sowing dates.
3. Import APSIM stage dates and align them with package hazard windows.

**Unit-test requirements:** Known thermal-time crossing dates; exact boundary crossing; incomplete season; leap-year behavior; multiple sowing dates; external stage mapping; stage non-overlap and order.

### 7.7 `climaterisk_capabilities()`

**Introduced:** 0.1.0  
**R file:** `R/capabilities.R`  
**Primary unit-test file:** `tests/testthat/test-capabilities.R`

**Signature**

```r
climaterisk_capabilities(
  feature = NULL,
  installed_only = FALSE,
  refresh = FALSE
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `feature` | Optional feature/engine filter. |
| `installed_only` | Return only capabilities currently available. |
| `refresh` | Re-query runtime package/backend availability. |

**Input classes:** Optional feature filter.

**Output class:** S3 `acr_capabilities`, implemented as a tibble with feature/backend/requirements/validation status.

**Minimum output contents:** `feature`, `engine`, `package`, `installed`, `version`, requirements and validation tier.

**Required validations:** Registry schema must be complete; installed package versions are detected without attaching packages.

**Backends:** `requireNamespace()` and internal registry.

**Algorithm/equation contract:** Join static capability registry with runtime availability/version checks.

**Three agronomic examples**

1. List backends available for chilling.
2. Check whether spatial mapping requirements are installed.
3. Inspect which scenario-bias-adjustment engines are available.

**Unit-test requirements:** Stable schema; installed-only filtering; absent optional package does not error; version detection; duplicate capability IDs prohibited.

### 7.8 `climaterisk_doctor()`

**Introduced:** 0.1.0  
**R file:** `R/doctor.R`  
**Primary unit-test file:** `tests/testthat/test-doctor.R`

**Signature**

```r
climaterisk_doctor(
  plan = NULL,
  features = NULL,
  python = FALSE,
  system = TRUE,
  verbose = TRUE
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `plan` | Optional `AcrPlan` to diagnose. |
| `features` | Optional feature list when no plan is supplied. |
| `python` | Inspect optional Python environment. |
| `system` | Inspect system executables/libraries when relevant. |
| `verbose` | Print concise diagnostics. |

**Input classes:** Optional `AcrPlan` and/or requested feature names.

**Output class:** S3 `acr_doctor` diagnostic report.

**Minimum output contents:** `checks`, `status`, `messages`, `versions`, `plan_compatibility`.

**Required validations:** Must not install or modify the system; only inspect. A plan-specific check should distinguish missing core data from missing optional backends.

**Backends:** Native R/system inspection; optional `reticulate` check when `python=TRUE`.

**Algorithm/equation contract:** Capability dependency traversal plus environment diagnostics.

**Three agronomic examples**

1. Check a minimal core installation before a maize GDD workflow.
2. Check optional `terra`/`sf` before spatial risk mapping.
3. Check Python environment before xclim golden-test validation.

**Unit-test requirements:** No side effects; informative absence of optional packages; plan-specific missing-variable detection; Python-off path works without `reticulate`.

### 7.9 `climaterisk_hazard()`

**Introduced:** 0.2.0  
**R file:** `R/hazard.R`  
**Primary unit-test file:** `tests/testthat/test-hazard.R`

**Signature**

```r
climaterisk_hazard(
  name,
  type,
  variable = NULL,
  threshold = NULL,
  direction = NULL,
  duration = 1L,
  aggregation = "event",
  parameters = list(),
  vulnerability = list(),
  reference = NA_character_,
  metadata = list(),
  validate = TRUE
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `name` | Human-readable hazard name. |
| `type` | Registered hazard family. |
| `variable` | Primary weather/balance variable or variable set. |
| `threshold` | Threshold value/function specification. |
| `direction` | Comparison direction, e.g. `above`, `below`, `between`. |
| `duration` | Minimum run/event duration. |
| `aggregation` | Event severity aggregation rule. |
| `parameters` | Additional hazard-specific parameters. |
| `vulnerability` | Optional severity-to-vulnerability definition. |
| `reference` | Scientific reference/provenance. |
| `metadata` | Additional metadata. |
| `validate` | Run S7 validation. |

**Input classes:** Hazard rule definition.

**Output class:** S7 `AcrHazard`.

**Minimum output contents:** S7 properties defined in Section 4.2.

**Required validations:** Type must be registered; duration positive integer; threshold compatible with variable units; disease/lodging proxy must be labelled as such; vulnerability stage IDs must be valid when crop supplied downstream; custom rules require stable identifier and documented function.

**Backends:** No analysis backend. Domain rule object.

**Algorithm/equation contract:** Formalizes hazard definition separately from detection. This is central to the indicator-hazard-risk separation.

**Three agronomic examples**

1. Define maize heat hazard as Tmax > 35 C for at least 2 consecutive days during flowering.
2. Define frost hazard for common bean using Tmin < 2 C during reproductive stages.
3. Define disease-favorable soybean period using temperature, RH and wetness-duration requirements.

**Unit-test requirements:** S7 type validation; invalid duration; incompatible threshold units; required disease proxy label; serialization; reference field retention.

### 7.10 `climaterisk_balance()`

**Introduced:** 0.2.0  
**R file:** `R/balance.R`  
**Primary unit-test file:** `tests/testthat/test-balance.R`

**Signature**

```r
climaterisk_balance(
  x,
  crop,
  soil,
  method = c("fao56", "bucket", "backend"),
  et0 = c("fao56_pm", "hargreaves", "provided"),
  irrigation = NULL,
  initial_depletion = 0,
  runoff = 0,
  capillary_rise = 0,
  backend = c("native", "pyfao56"),
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Weather input. |
| `crop` | Crop definition with root/Kc parameters. |
| `soil` | Soil water parameter list. |
| `method` | Water-balance formulation. |
| `et0` | ET0 calculation route. |
| `irrigation` | Optional irrigation schedule/vector. |
| `initial_depletion` | Initial root-zone depletion. |
| `runoff` | Scalar/vector/runoff rule. |
| `capillary_rise` | Scalar/vector capillary rise. |
| `backend` | Native or optional backend. |
| `...` | Method/backend-specific arguments. |

**Input classes:** `acr_weather`, `AcrCrop`, soil parameter list, optional irrigation.

**Output class:** S3 `acr_balance` with daily ET0, ETc, TAW, RAW, depletion, stress coefficient, surplus and closure diagnostics.

**Minimum output contents:** `daily`, `closure`, `soil`, `crop_water`, `et0_method`, `diagnostics`.

**Required validations:** Field capacity > wilting point; root depth > 0; p in [0,1]; precipitation/irrigation nonnegative; ET0 method-specific required inputs; initial depletion in [0,TAW].

**Backends:** Native FAO-56 route required. `pyfao56` only optional cross-language/backend route.

**Algorithm/equation contract:** Daily root-zone depletion with explicit runoff, irrigation, capillary rise, crop ET and drainage. Water deficit and water excess derived from the balance, not from rainfall alone.

**Three agronomic examples**

1. Root-zone water stress for rainfed maize in a tropical station.
2. Compare irrigated versus rainfed bean under the same weather.
3. Estimate water-excess days for soybean on a low-storage versus high-storage soil.

**Unit-test requirements:** Daily mass-balance closure; hand-computed two-day case; zero-rainfall drydown; irrigation replenishment; TAW/RAW bounds; ET0 benchmark; optional `pyfao56` golden test.

### 7.11 `climaterisk_extremes()`

**Introduced:** 0.2.0  
**R file:** `R/extremes.R`  
**Primary unit-test file:** `tests/testthat/test-extremes.R`

**Signature**

```r
climaterisk_extremes(
  x,
  hazard,
  crop = NULL,
  stages = NULL,
  method = c("threshold", "runs", "eva"),
  eva = list(),
  backend = c("native", "extRemes"),
  na_policy = c("propagate", "break_run", "omit"),
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Weather or water-balance input. |
| `hazard` | `AcrHazard` rule. |
| `crop` | Optional crop definition. |
| `stages` | Optional precomputed stage windows/filter. |
| `method` | Threshold, runs, or extreme-value analysis. |
| `eva` | Extreme-value-analysis options. |
| `backend` | Native or `extRemes` route. |
| `na_policy` | How missing values affect runs/events. |
| `...` | Backend-specific options. |

**Input classes:** `acr_weather`/`acr_balance`, `AcrHazard`, optional `AcrCrop`/`acr_stage`.

**Output class:** S3 `acr_event` with event start/end, duration, peak, cumulative severity, stage overlap and occurrence.

**Minimum output contents:** `events`, `daily_flags`, `stage_overlap`, `severity`, `diagnostics`.

**Required validations:** Temporal resolution must satisfy hazard rule; hourly-duration rules cannot be inferred from daily data unless a documented reconstruction method is explicitly requested; stage alignment must be unambiguous.

**Backends:** Native threshold/run engine. `extRemes` for EVA/return levels and non-stationary models when requested.

**Algorithm/equation contract:** Detect contiguous events after unit-standardized thresholding. Align event intervals with dynamic stage windows. Optional EVA summarizes event maxima/peaks, not raw stage risk.

**Three agronomic examples**

1. Detect flowering-stage maize heat waves.
2. Detect frost events overlapping bean emergence.
3. Detect pre-harvest rainfall events for wheat.

**Unit-test requirements:** Exact run segmentation; event crossing year boundaries; NA breaks; stage overlap percentage; severity formula; no false event below minimum duration; `extRemes` golden fixture.

### 7.12 `climaterisk_probability()`

**Introduced:** 0.2.0  
**R file:** `R/probability.R`  
**Primary unit-test file:** `tests/testthat/test-probability.R`

**Signature**

```r
climaterisk_probability(
  x,
  group_by = c("hazard", "stage", "location", "sowing_date", "cultivar"),
  occurrence = "event",
  method = c("empirical", "wilson", "beta"),
  conf = 0.95,
  weights = NULL,
  min_n = 10L,
  vulnerability = TRUE,
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Event/compound-event object. |
| `group_by` | Dimensions over which probabilities are estimated. |
| `occurrence` | Occurrence indicator/column. |
| `method` | Probability/interval method. |
| `conf` | Confidence/credible interval level. |
| `weights` | Optional explicit weights. |
| `min_n` | Minimum denominator before a small-sample warning. |
| `vulnerability` | Whether to summarize stored vulnerability-adjusted risk. |
| `...` | Additional method options. |

**Input classes:** `acr_event`, `acr_compound`, or compatible event table.

**Output class:** S3 `acr_risk` with n, event count, empirical probability, interval, severity summaries and optional vulnerability-adjusted risk.

**Minimum output contents:** `probability`, `interval`, `severity`, `vulnerability_risk`, `denominator`, `definitions`.

**Required validations:** Denominator is valid years/members only; missing years are not automatically classified as no-event; weights positive and normalized; minimum n warning; vulnerability curve provenance present.

**Backends:** Native binomial/interval calculations. No backend required.

**Algorithm/equation contract:** Compute occurrence probability separately from severity and vulnerability-adjusted expectation. Wilson interval is the frequentist default when intervals requested.

**Three agronomic examples**

1. Historical probability of maize flowering heat stress.
2. Probability of late frost during bean emergence.
3. Probability of harvest rain for each wheat sowing date.

**Unit-test requirements:** k=0 and k=n interval edge cases; known Wilson interval; denominator excludes invalid years; weighted probabilities; grouping; vulnerability off/on separation.

### 7.13 `climaterisk_completion()`

**Introduced:** 0.3.0  
**R file:** `R/completion.R`  
**Primary unit-test file:** `tests/testthat/test-completion.R`

**Signature**

```r
climaterisk_completion(
  x,
  crop,
  sowing_dates,
  deadline = NULL,
  fatal_hazards = NULL,
  by = c("year", "member"),
  conf = 0.95,
  interval = c("wilson", "beta"),
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Weather input. |
| `crop` | Crop/cultivar definition. |
| `sowing_dates` | Candidate sowing dates. |
| `deadline` | Biological/agronomic completion deadline. |
| `fatal_hazards` | Optional hazard rules that independently cause failure. |
| `by` | Replicate dimension, historical year or ensemble member. |
| `conf` | Interval level. |
| `interval` | Wilson or beta interval. |
| `...` | Stage/extreme options. |

**Input classes:** `acr_weather`, `AcrCrop`, candidate sowing dates and optional fatal-event rules.

**Output class:** S3 `acr_completion` with completion indicator by replicate, maturity-date distribution, probability, interval and failure reason.

**Minimum output contents:** `replicates`, `summary`, `maturity_distribution`, `failure_reasons`.

**Required validations:** Maturity thermal requirement required for thermal-time mode; deadline date/rule explicit; fatal hazards reported separately from thermal incompletion.

**Backends:** Uses `climaterisk_stage()` and optionally `climaterisk_extremes()`.

**Algorithm/equation contract:** Run dynamic phenology by historical year/member and sowing date, classify cycle completion, summarize probability and maturity timing.

**Three agronomic examples**

1. Compare early and late maize cultivars for probability of completing the cycle before a fixed end-of-season date.
2. Estimate bean cycle completion under historical cool years.
3. Compare maturity probability under baseline and future scenario ensembles.

**Unit-test requirements:** Known complete/incomplete synthetic years; exact maturity threshold; deadline boundary; separate fatal-hazard failure; probability and CI; cultivar ordering recovery.

### 7.14 `climaterisk_sowing()`

**Introduced:** 0.3.0  
**R file:** `R/sowing.R`  
**Primary unit-test file:** `tests/testthat/test-sowing.R`

**Signature**

```r
climaterisk_sowing(
  x,
  crop,
  hazards,
  sowing_dates,
  constraints = NULL,
  objectives = NULL,
  completion_min = NULL,
  pareto = TRUE,
  weights = NULL,
  uncertainty = NULL,
  backend = "auto",
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Weather object or `AcrPlan`. |
| `crop` | Crop/cultivar definition. |
| `hazards` | Hazards included in the decision vector. |
| `sowing_dates` | Candidate sowing-date grid. |
| `constraints` | Hard acceptability constraints. |
| `objectives` | Risk/completion objectives and direction. |
| `completion_min` | Optional minimum completion probability. |
| `pareto` | Compute Pareto-efficient candidates. |
| `weights` | Optional user-supplied utility weights; never inferred. |
| `uncertainty` | Optional uncertainty settings/object. |
| `backend` | Backend routing policy. |
| `...` | Advanced options. |

**Input classes:** `acr_weather` or `AcrPlan`, `AcrCrop`, hazards and candidate sowing dates.

**Output class:** S3 `acr_sowing` with risk matrix, feasibility flags, completion probability, Pareto status and optional explicit weighted utility.

**Minimum output contents:** `risk_matrix`, `constraints`, `pareto`, `window`, `completion`, `uncertainty`.

**Required validations:** At least two candidate dates; all objectives oriented as minimize/maximize; weights accepted only when explicitly supplied and sum to positive value; constraints have declared units/scales.

**Backends:** Orchestrates stage, extremes, probability, completion and optional balance/uncertainty.

**Algorithm/equation contract:** Evaluate each candidate date across years/members, compute vector risk outcomes, apply hard constraints, identify Pareto-efficient dates. Weighted score is optional only.

**Three agronomic examples**

1. Find Pareto-efficient maize sowing dates balancing flowering heat, dry spell and harvest rain.
2. Identify bean sowing dates with at least 80% cycle completion and low frost risk.
3. Compare soybean windows under two soil water-storage classes.

**Unit-test requirements:** Synthetic recovery of known safe window; Pareto dominance; constraint filtering; no automatic weights; invariance to row order; missing hazard handling; completion threshold.

### 7.15 `climaterisk_compare()`

**Introduced:** 0.3.0  
**R file:** `R/compare.R`  
**Primary unit-test file:** `tests/testthat/test-compare.R`

**Signature**

```r
climaterisk_compare(
  ...,
  metric = c("risk", "completion", "window", "scenario_change"),
  align = c("intersection", "union"),
  rank = c("none", "pareto"),
  conf = 0.95,
  labels = NULL
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `...` | Two or more compatible result objects. |
| `metric` | Comparison target. |
| `align` | Use common strata only or union with explicit missingness. |
| `rank` | No ranking or Pareto ranking. |
| `conf` | Interval level for contrasts where available. |
| `labels` | Optional readable labels. |

**Input classes:** Two or more compatible `acr_sowing`, `acr_completion`, `acr_risk` or `acr_scenario` objects.

**Output class:** S3 `acr_comparison` with aligned metrics, contrasts, uncertainty and optional Pareto ranking.

**Minimum output contents:** `aligned`, `contrasts`, `uncertainty`, `definition_audit`, optional `pareto`.

**Required validations:** Objects must share compatible definitions or differences must be explicitly reported; risk metrics with different thresholds cannot be silently compared as identical.

**Backends:** Native.

**Algorithm/equation contract:** Align comparable strata, compute absolute/relative differences and uncertainty where available. Preserve definition differences.

**Three agronomic examples**

1. Compare early versus late maize cultivar risk profiles.
2. Compare two sowing-window strategies for bean.
3. Compare baseline versus future cultivar ranking stability.

**Unit-test requirements:** Definition mismatch warning; correct alignment; contrast arithmetic; uncertainty propagation where independent/paired specified; ranking stability; label handling.

### 7.16 `climaterisk_compound()`

**Introduced:** 0.4.0  
**R file:** `R/compound.R`  
**Primary unit-test file:** `tests/testthat/test-compound.R`

**Signature**

```r
climaterisk_compound(
  x,
  relation = c("concurrent", "sequential", "conditional"),
  window = 0L,
  order = NULL,
  method = c("logical", "empirical", "run", "copula"),
  copula_family = "auto",
  stage = NULL,
  backend = "native",
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | List of event objects. |
| `relation` | Concurrent, sequential or conditional relationship. |
| `window` | Maximum allowed temporal separation. |
| `order` | Required hazard order for sequential analyses. |
| `method` | Logical, empirical, run-based or copula method. |
| `copula_family` | Explicit/automatic copula family when method is `copula`. |
| `stage` | Optional stage filter. |
| `backend` | Compound-event backend. |
| `...` | Backend/model options. |

**Input classes:** List of at least two `acr_event` objects or compatible hazard-event tables.

**Output class:** S3 `acr_compound` with matched events, relation, joint/conditional probability inputs and compound severity descriptors.

**Minimum output contents:** `matched_events`, `relation`, `joint_summary`, `dependence`, `diagnostics`.

**Required validations:** Hazards share temporal scale/location; sequential order defined when needed; `window >= 0`; copula requires sufficient sample and continuous/ordinal severity inputs; dependence diagnostics reported.

**Backends:** Native logical/run/empirical engine; optional `copula`/`VineCopula` style backend if later selected and validated.

**Algorithm/equation contract:** Temporal interval matching for concurrent events; ordered event matching for sequential hazards; empirical joint/conditional probabilities; optional copula modeling.

**Three agronomic examples**

1. Concurrent flowering heat plus root-zone water deficit in maize.
2. Drought followed within 10 days by intense rainfall.
3. Heavy rain followed by high wind as a cereal lodging-proxy sequence.

**Unit-test requirements:** Known overlapping intervals; no-overlap case; order reversal; exact sequential window; empirical joint probability; simulated correlated hazards; copula path skipped when sample too small.

### 7.17 `climaterisk_uncertainty()`

**Introduced:** 0.4.0  
**R file:** `R/uncertainty.R`  
**Primary unit-test file:** `tests/testthat/test-uncertainty.R`

**Signature**

```r
climaterisk_uncertainty(
  object,
  sources = c("years"),
  method = c("bootstrap", "monte_carlo", "ensemble", "decompose"),
  R = 1000L,
  block_length = NULL,
  distributions = NULL,
  conf = 0.95,
  seed = 20260831L,
  parallel = FALSE,
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `object` | Supported result to be propagated/resampled. |
| `sources` | Uncertainty sources. |
| `method` | Bootstrap, Monte Carlo, ensemble or decomposition. |
| `R` | Number of resamples/draws. |
| `block_length` | Block size for dependent temporal bootstrap. |
| `distributions` | Parameter distributions/bounds. |
| `conf` | Interval level. |
| `seed` | Frozen reproducibility seed. |
| `parallel` | Enable optional parallel execution. |
| `...` | Method-specific options. |

**Input classes:** Supported risk/sowing/completion/scenario object plus uncertainty specification.

**Output class:** S3 `acr_uncertainty` with draws/resamples or compact summaries, intervals, sensitivity and provenance.

**Minimum output contents:** `summary`, optional `draws`, `sources`, `sensitivity`, `seed`, `diagnostics`.

**Required validations:** R positive integer; seed always recorded; bootstrap resampling unit appropriate to temporal dependence; parameter distributions bounded to scientifically valid ranges; ensemble members not treated as independent if grouping says otherwise.

**Backends:** Native bootstrap/Monte Carlo; optional `future` for parallelism; advanced Bayesian backend is not required.

**Algorithm/equation contract:** Resample years/blocks, propagate parameter distributions, summarize ensemble spread and optionally decompose sources. Heavy runs can be developer-precomputed for vignettes.

**Three agronomic examples**

1. Bootstrap uncertainty in maize heat-risk probability.
2. Monte Carlo uncertainty from cultivar thermal requirement and heat threshold.
3. Decompose future soybean risk across GCM, member and parameter sources.

**Unit-test requirements:** Seed reproducibility; bootstrap dimensions; invalid parameter draws rejected/resampled explicitly; CI coverage on toy model; serial/parallel agreement; ensemble grouping.

### 7.18 `climaterisk_map()`

**Introduced:** 0.5.0  
**R file:** `R/map.R`  
**Primary unit-test file:** `tests/testthat/test-map.R`

**Signature**

```r
climaterisk_map(
  x,
  metric,
  geometry = NULL,
  method = c("native_grid", "join", "interpolate"),
  interpolation = NULL,
  mask = NULL,
  crs = NULL,
  uncertainty = TRUE,
  backend = c("terra", "sf"),
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Spatially indexed result object. |
| `metric` | Result metric to map. |
| `geometry` | Optional target `sf`/`SpatRaster` geometry. |
| `method` | Native grid reshape, vector join or explicit interpolation. |
| `interpolation` | Interpolation specification when requested. |
| `mask` | Optional spatial/quality mask. |
| `crs` | Optional target CRS. |
| `uncertainty` | Carry uncertainty/coverage layers. |
| `backend` | `terra` or `sf`. |
| `...` | Spatial backend options. |

**Input classes:** Risk/sowing/completion/scenario result with location/grid identifiers; optional `sf`/`SpatRaster` geometry.

**Output class:** S3 `acr_map` containing `SpatRaster` or `sf` layer plus map metadata/coverage mask.

**Minimum output contents:** `layer`, `uncertainty_layer`, `coverage`, `crs`, `mapping_method`, `provenance`.

**Required validations:** CRS present and valid; interpolation never implicit; uncertainty/coverage masks retained; no extrapolation beyond allowed domain unless requested.

**Backends:** `terra` preferred for grids; `sf` for vector/point outputs; interpolation backend optional.

**Algorithm/equation contract:** Join or reshape computed metrics to spatial support. Mapping does not alter underlying risk calculation.

**Three agronomic examples**

1. Map maize heat risk across a small gridded region.
2. Map sowing-window length by municipality.
3. Map future-minus-baseline completion probability with uncertainty mask.

**Unit-test requirements:** CRS retention; exact cell/location alignment; no interpolation default; mask behavior; raster dimensions; NA coverage; deterministic output order.

### 7.19 `climaterisk_zarc()`

**Introduced:** 0.5.0  
**R file:** `R/zarc.R`  
**Primary unit-test file:** `tests/testthat/test-zarc.R`

**Signature**

```r
climaterisk_zarc(
  source = c("bundled", "file", "official"),
  path = NULL,
  crop = NULL,
  uf = NULL,
  municipality = NULL,
  soil_class = NULL,
  cycle_group = NULL,
  season = NULL,
  compare = NULL,
  cache = TRUE,
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `source` | Bundled fixture, local file or official online source. |
| `path` | Local file/URL-like connector input accepted by the selected source route. |
| `crop` | Crop filter. |
| `uf` | Brazilian state filter. |
| `municipality` | Municipality filter/code. |
| `soil_class` | ZARC soil/water-storage class filter. |
| `cycle_group` | Cultivar-cycle group. |
| `season` | Crop season. |
| `compare` | Optional package-derived result to compare. |
| `cache` | Cache optional official download. |
| `...` | Parser/comparison options. |

**Input classes:** Bundled official-data subset, local CSV or optional official online resource; optional `acr_sowing`/`acr_risk` comparison object.

**Output class:** S3 `acr_zarc` with standardized official categories, provenance and optional agreement/disagreement analysis.

**Minimum output contents:** `zarc`, `filters`, `source_metadata`, optional `comparison`, `agreement`.

**Required validations:** Required official columns; season/crop identifiers; source update metadata; online route optional and cached; never relabel package-derived risk as official ZARC.

**Backends:** Native CSV parser; optional `httr2` for online retrieval; `sf`/IBGE geometry only if mapping requested elsewhere.

**Algorithm/equation contract:** Normalize official schema, harmonize sowing periods/cycle groups and compare with package-derived windows using confusion/agreement summaries.

**Three agronomic examples**

1. Read the bundled ZARC subset for offline teaching.
2. Compare a maize `acr_sowing` result with official sowing-period risk classes.
3. Summarize disagreement by cultivar cycle group.

**Unit-test requirements:** Frozen CSV parser; official column normalization; unknown crop code; offline example never calls internet; comparison matching; confusion matrix totals; provenance/update date retained.

### 7.20 `climaterisk_scenario()`

**Introduced:** 0.6.0  
**R file:** `R/scenario.R`  
**Primary unit-test file:** `tests/testthat/test-scenario.R`

**Signature**

```r
climaterisk_scenario(
  reference,
  future,
  crop,
  hazards,
  baseline_period,
  future_period,
  bias_adjustment = c("none", "qmap", "xsdba"),
  training_period = NULL,
  comparison = c("absolute", "delta", "ratio"),
  scenario_metadata = list(),
  backend = "auto",
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `reference` | Observed/reference/historical climate input. |
| `future` | Future-model ensemble input. |
| `crop` | Crop/cultivar definition. |
| `hazards` | Hazard definitions kept identical unless an adaptation scenario explicitly changes them. |
| `baseline_period` | Reference period. |
| `future_period` | Future time slice. |
| `bias_adjustment` | Bias-adjustment route. |
| `training_period` | Training-only period for adjustment. |
| `comparison` | Absolute, delta or ratio summaries. |
| `scenario_metadata` | GCM/member/SSP/calendar/provenance metadata. |
| `backend` | R-native or optional backend policy. |
| `...` | Bias/model options. |

**Input classes:** Historical/reference and future weather ensembles plus crop/hazard definitions.

**Output class:** S3 `acr_scenario` containing baseline and future risk, deltas, ensemble agreement, sowing-window shifts and full scenario provenance.

**Minimum output contents:** `baseline`, `future`, `change`, `ensemble_agreement`, `scenario_metadata`, `uncertainty`.

**Required validations:** Calendar consistency or explicit conversion; overlapping training period for bias adjustment; GCM/member/SSP metadata; bias method applied variable-wise with warnings for extrapolation.

**Backends:** R-native route with selected bias-adjustment package; optional Python `xsdba`; underlying risk engine remains R.

**Algorithm/equation contract:** Standardize scenarios, optionally bias-adjust using training-only information, rerun identical agronomic risk definitions, compute absolute and relative changes and ensemble agreement.

**Three agronomic examples**

1. Change in maize flowering heat risk under an SSP scenario.
2. Shift in soybean Pareto sowing window between baseline and future period.
3. Compare completion probability of early and late cultivars across GCM members.

**Unit-test requirements:** No leakage from future period into bias training; calendar fixture; member grouping; delta arithmetic; identical reference/future gives zero delta; Python/R golden fixture when enabled.

### 7.21 `climaterisk_workflow()`

**Introduced:** 0.9.0  
**R file:** `R/workflow.R`  
**Primary unit-test file:** `tests/testthat/test-workflow.R`

**Signature**

```r
climaterisk_workflow(
  plan,
  stages = TRUE,
  indices = TRUE,
  extremes = TRUE,
  probability = TRUE,
  completion = FALSE,
  sowing = FALSE,
  compound = FALSE,
  uncertainty = FALSE,
  map = FALSE,
  cache = FALSE,
  seed = NULL,
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `plan` | `AcrPlan`. |
| `stages` | Execute stage layer. |
| `indices` | Execute index layer. |
| `extremes` | Execute single-hazard event layer. |
| `probability` | Execute probability layer. |
| `completion` | Execute cycle-completion layer. |
| `sowing` | Execute sowing-decision layer. |
| `compound` | Execute compound-event layer. |
| `uncertainty` | Execute uncertainty layer. |
| `map` | Execute spatial layer. |
| `cache` | Use validated cache keyed by hashes. |
| `seed` | Workflow seed overriding/confirming plan seed. |
| `...` | Step-specific options. |

**Input classes:** S7 `AcrPlan`.

**Output class:** S3 `acr_workflow` containing ordered results, dependency graph, timings, warnings and provenance.

**Minimum output contents:** `plan`, `graph`, `results`, `timings`, `warnings`, `provenance`.

**Required validations:** Dependency graph acyclic; requested steps have required inputs; stochastic components receive recorded seed; cached results validated against input hash.

**Backends:** Native sequential engine. Optional future integration with `targets`, but not required for core use.

**Algorithm/equation contract:** Execute an auditable directed workflow using public functions and return each intermediate object rather than a hidden monolith.

**Three agronomic examples**

1. Complete historical maize heat/dry-spell workflow.
2. Apple chilling plus frost workflow.
3. Spatial soybean sowing-window plus scenario workflow.

**Unit-test requirements:** Correct execution order; step disabling; input-hash cache invalidation; error propagation; deterministic seed; intermediate objects accessible; no duplicated computation where cached.

### 7.22 `climaterisk_report()`

**Introduced:** 0.9.0  
**R file:** `R/report.R`  
**Primary unit-test file:** `tests/testthat/test-report.R`

**Signature**

```r
climaterisk_report(
  x,
  format = c("html", "pdf", "docx", "md"),
  template = c("standard", "technical", "zarc_compare", "scenario"),
  output_file = NULL,
  language = c("en", "pt-BR"),
  include = c("methods", "results", "uncertainty", "provenance"),
  render = TRUE,
  ...
)
```

**Arguments**

| Argument | Contract |
|---|---|
| `x` | Major analysis/workflow object. |
| `format` | Output format. |
| `template` | Report template. |
| `output_file` | Destination path. |
| `language` | Report language. |
| `include` | Sections to include. |
| `render` | Render final document or return prepared report source. |
| `...` | Renderer/template options. |

**Input classes:** Any major result or `acr_workflow`.

**Output class:** S3 `acr_report` plus generated file path when rendered.

**Minimum output contents:** `source`, optional `file`, `format`, `template`, `object_hash`, `render_metadata`.

**Required validations:** Report states method definitions, thresholds and provenance; unsupported render tool gives actionable error; no claims beyond available validation tier; ZARC comparison labelled as comparison.

**Backends:** Quarto preferred if available; R Markdown alternative; Markdown-only route must remain possible without external renderer.

**Algorithm/equation contract:** Transform object metadata/tables/plots into template sections. Reporting never recomputes scientific results unless explicitly requested.

**Three agronomic examples**

1. Generate Portuguese technical maize historical-risk report.
2. Generate scenario-change HTML report for soybean.
3. Generate ZARC comparison report with agreement table and map references.

**Unit-test requirements:** Markdown route works without Pandoc; threshold definitions included; language labels; output path; no recomputation; ZARC disclaimer; missing renderer handled.

---

## 7.23 Internal S7 generics and multiple dispatch

S7 should be used for semantic compatibility, not to expose dozens of generics.

Recommended internal generics:

```r
acr_requirements <- S7::new_generic("x")
acr_validate_spec <- S7::new_generic("x")
acr_compatible <- S7::new_generic(c("crop", "hazard"))
```

Illustrative double dispatch:

```r
S7::method(acr_compatible, list(AcrCrop, AcrHazard)) <-
  function(crop, hazard) {
    # Verify that required stages, variables and units can be resolved.
    # Return a structured compatibility result, not only TRUE/FALSE.
  }
```

Use cases:

- confirm that a hazard vulnerability rule references stages defined by the crop;
- determine required weather variables from a hazard specification;
- validate that a crop water-stress definition is compatible with available soil/crop parameters.

Do not use multiple dispatch for numerical kernels when a simple function is clearer.

## 7.24 `testthat` contract templates

### S7 crop contract

```r
test_that("AcrCrop rejects unordered thermal stages", {
  expect_error(
    climaterisk_crop(
      name = "maize",
      stages = list(
        list(stage_id = "flowering", thermal_start = 700, thermal_end = 600)
      )
    )
  )
})
```

### Growing-degree-day known truth

```r
test_that("GDD matches hand calculation", {
  w <- climaterisk_weather(
    data.frame(
      date = as.Date("2026-01-01") + 0:2,
      tmin = c(10, 12, 14),
      tmax = c(30, 28, 26),
      rain = 0
    ),
    variables = c(tmin = "tmin", tmax = "tmax", precip = "rain"),
    units = c(tmin = "degC", tmax = "degC", precip = "mm")
  )

  out <- climaterisk_indices(
    w,
    indices = "gdd",
    method = list(gdd = list(tbase = 10))
  )

  expect_equal(out$values$value, c(10, 10, 10), tolerance = 1e-12)
})
```

### Water-balance closure

```r
test_that("FAO56 balance closes numerically", {
  b <- climaterisk_balance(
    acr_demo_tropical,
    crop = maize_early,
    soil = soil_demo,
    method = "fao56"
  )

  expect_lt(max(abs(b$closure$residual), na.rm = TRUE), 1e-8)
})
```

### Pareto sowing-window recovery

```r
test_that("known safe sowing window is recovered", {
  out <- run_frozen_sowing_scenario("safe_window_001")
  expect_true(all(out$pareto$date %in% expected_safe_dates("safe_window_001")))
})
```

### ZARC offline guarantee

```r
test_that("bundled ZARC example requires no internet", {
  expect_no_error(
    z <- climaterisk_zarc(source = "bundled", crop = "milho")
  )
  expect_true(nrow(z$zarc) > 0)
})
```

---

## 8. Supporting internal functions and files

Recommended internal source files:

```text
R/
  classes-s7.R
  classes-s3.R
  constructors.R
  validators.R
  registry-indices.R
  registry-hazards.R
  registry-backends.R
  conditions.R
  hash-provenance.R
  units.R
  calendar.R
  runs.R
  phenology-thermal.R
  phenology-external.R
  water-et0.R
  water-fao56.R
  vulnerability.R
  pareto.R
  intervals.R
  backend-chillR.R
  backend-SPEI.R
  backend-extRemes.R
  backend-terra.R
  backend-sf.R
  backend-zarc.R
  backend-rwofost.R
  backend-apsimx.R
  backend-dssat.R
  backend-reticulate.R
  print.R
  summary.R
  plot.R
  as-data-frame.R
  package.R
```

### 8.1 Required S3 methods

At minimum:

```r
print.acr_weather()
print.acr_stage()
print.acr_event()
print.acr_risk()
print.acr_sowing()
print.acr_scenario()
print.acr_workflow()

summary.acr_qc()
summary.acr_event()
summary.acr_risk()
summary.acr_completion()
summary.acr_sowing()
summary.acr_uncertainty()
summary.acr_scenario()

plot.acr_stage()
plot.acr_event()
plot.acr_risk()
plot.acr_sowing()
plot.acr_uncertainty()
plot.acr_scenario()

as.data.frame.acr_index()
as.data.frame.acr_event()
as.data.frame.acr_risk()
as.data.frame.acr_completion()
as.data.frame.acr_sowing()
```

`ggplot2` must remain optional. Base plotting or data-return methods must allow use without it.

---

## 9. Backend policy

### 9.1 Core versus optional

**Core Imports:**

```text
S7
cli
rlang
vctrs
tibble
```

Base/recommended R packages should be used where sufficient.

**Suggested optional backends:**

```text
chillR
SPEI
extRemes
terra
sf
qmap
Rwofost
apsimx
reticulate
httr2
future
ggplot2
knitr
rmarkdown
quarto
testthat
waldo
```

Additional packages should be added only after an implemented function requires them.

### 9.2 Python

Python is never required for:

- package installation;
- routine weather QC;
- GDD;
- stage calculation;
- native water balance;
- threshold hazards;
- probability;
- sowing-window analysis;
- basic mapping.

Optional Python backends/golden tests may use:

```text
xclim
climate_indices
pyet
pyfao56
pyextremes
xsdba
PCSE
AquaCrop-OSPy
```

Cross-language comparisons must use frozen data and explicit numerical tolerances.

---

## 10. Agronomic teaching and validation datasets

All datasets must be small, reproducible, offline and documented.

```text
acr_demo_tropical
    Daily tropical annual-crop weather, suitable for maize/bean GDD and heat.

acr_demo_semiarid
    Semi-arid daily weather with controlled dry spells and water-balance stress.

acr_demo_frost
    Southern/subtropical daily weather with known frost events.

acr_demo_chill
    Hourly/daily perennial-fruit weather for chilling and budbreak examples.

acr_demo_lodging
    Cereal weather plus wind/rain and plant parameters for proxy/mechanistic teaching.

acr_demo_disease
    Hourly temperature/RH/wetness weather with known favorable periods.

acr_demo_grid
    Small gridded weather/risk cube for `terra`/`sf` examples.

acr_demo_cmip
    Small synthetic CMIP-style baseline/future ensemble with model/member metadata.

acr_demo_cultivars
    Contrasting crop/cultivar thermal requirements and stage vulnerabilities.

acr_demo_zarc
    Small licensed/provenance-preserving subset for offline ZARC interoperability.
```

Each dataset needs:

```text
data-raw/<dataset>.R
seed if simulated
source/license
units
expected properties
known truth where applicable
dataset hash
documentation in R/data.R
```

---

## 11. Frozen simulation battery

Create a reproducible simulation registry in:

```text
inst/validation/scenarios.csv
```

Minimum scenarios:

1. thermal-time crop with known stage dates;
2. heat event shifted across phenological stages;
3. dry-spell duration and recovery;
4. correlated heat + drought;
5. rain + wind lodging proxy;
6. climate trend and non-stationary risk;
7. known safe sowing window;
8. known cultivar thermal ranking;
9. missing-data stress tests;
10. spatial gradient with known risk surface.

Columns:

```text
scenario_id
scientific_question
DGP
seed
years_members
crop
hazards
known_truth
expected_behavior
validation_metric
```

---

## 12. Test architecture

Recommended test files:

```text
tests/testthat/
  test-weather.R
  test-qc.R
  test-crop.R
  test-plan.R
  test-indices.R
  test-stage.R
  test-capabilities.R
  test-doctor.R
  test-hazard.R
  test-balance.R
  test-extremes.R
  test-probability.R
  test-completion.R
  test-sowing.R
  test-compare.R
  test-compound.R
  test-uncertainty.R
  test-map.R
  test-zarc.R
  test-scenario.R
  test-workflow.R
  test-report.R
  test-s7-contracts.R
  test-s3-methods.R
  test-provenance.R
  test-units.R
  test-calendars.R
  test-golden-chillR.R
  test-golden-SPEI.R
  test-golden-extRemes.R
  test-golden-python.R
```

### 12.1 Four validation tiers

**Tier 1: analytical truth**

- hand calculations;
- exact threshold/run cases;
- deterministic synthetic phenology;
- water-balance closure.

**Tier 2: backend agreement**

- `chillR`;
- `SPEI`;
- `extRemes`;
- selected R/Python engines.

**Tier 3: simulation behavior**

- bias/calibration;
- safe-window recovery;
- compound-event recovery;
- cultivar ranking;
- uncertainty interval behavior.

**Tier 4: external validation**

- observed phenology;
- agronomic damage/yield anomaly datasets where available;
- field/extension sowing recommendations;
- official ZARC comparison as an external benchmark.

---

## 13. Documentation plan

Long-form vignettes:

```text
v00-overview.Rmd
v01-weather-qc-units.Rmd
v02-crop-profiles-phenology.Rmd
v03-thermal-chill-indices.Rmd
v04-water-balance-dry-spells.Rmd
v05-heat-cold-extremes.Rmd
v06-stage-specific-risk.Rmd
v07-sowing-windows-cycle-completion.Rmd
v08-compound-events.Rmd
v09-disease-lodging.Rmd
v10-spatial-risk-zarc.Rmd
v11-climate-scenarios-uncertainty.Rmd
v12-crop-model-interoperability.Rmd
v13-foundations-to-advanced-tutorial.Rmd
```

Every exported function must have at least three scientifically distinct examples distributed between manuals and vignettes.

Heavy uncertainty/scenario examples should be precomputed in developer scripts and stored with seed, package versions, input hashes and algorithm settings.

---

## 14. Detailed release scope

### 14.1 Version 0.1.0: foundations

Implement:

```text
weather schema
QC
S7 AcrCrop
S7 AcrPlan
GDD and core indices
thermal-time stages
capability registry
doctor
S3 print/summary basics
three-example documentation
first four teaching datasets
```

Required validation before freezing 0.1.0:

```text
all R files parse
S7 contract tests
GDD hand tests
stage known-truth tests
QC tests
examples run
vignettes v00-v03 render
R CMD build
R CMD check --as-cran on exact tarball
```

### 14.2 Version 0.2.0: hazards and historical risk

Add:

```text
AcrHazard
FAO-56 water balance
heat/cold/frost
dry spell
water deficit/excess
harvest rain
historical probability
```

### 14.3 Version 0.3.0: sowing and cultivar decisions

Add:

```text
cycle completion
candidate sowing grid
constraints
Pareto analysis
cultivar comparison
```

### 14.4 Version 0.4.0: compound risk and uncertainty

Add:

```text
concurrent events
sequential events
generic disease-favorable engine
lodging proxy
bootstrap
Monte Carlo
ensemble uncertainty
```

Mechanistic lodging remains optional and cannot be claimed unless its input requirements and validation are satisfied.

### 14.5 Version 0.5.0: spatial and ZARC

Add:

```text
terra/sf mapping
coverage masks
official ZARC parser
offline ZARC teaching subset
agreement/disagreement summaries
```

### 14.6 Version 0.6.0: climate scenarios

Add:

```text
AcrScenarioSpec
baseline/future comparison
bias-adjustment metadata
GCM/member/SSP preservation
risk deltas
sowing-window shifts
ensemble agreement
```

### 14.7 Version 0.7.0: crop-model interoperability

Adapters:

```text
Rwofost
APSIM
DSSAT
PCSE
AquaCrop where scientifically appropriate
```

The adapter imports phenology/state variables. It does not reimplement these models.

### 14.8 Version 0.8.0: forecast-oriented validation

Optional extension:

```text
seasonal ensemble inputs
hindcast verification
reliability/calibration
forecast skill
decision validation
```

Do not expand this module if it compromises the 1.0 core.

### 14.9 Version 0.9.0: workflow, reporting and performance

Add:

```text
auditable workflow
report templates
large-grid chunking
performance profiling
documentation consolidation
```

### 14.10 Version 1.0.0: consolidated scientific release

Requirements:

```text
API frozen
all documented exports have >= 3 examples
all planned core datasets frozen
simulation battery frozen
golden tests complete
quantitative validation summarized
all vignettes complete
README/NEWS/ARCHITECTURE/VALIDATION complete
source tarball built by R CMD build
R CMD check --as-cran run on exact immutable tarball
SHA-256 recorded
software-paper evidence package archived
```

---

## 15. Package directory target

```text
agriClimateRisk/
├── DESCRIPTION
├── NAMESPACE
├── LICENSE
├── NEWS.md
├── README.Rmd
├── README.md
├── R/
├── man/
├── tests/
│   └── testthat/
├── vignettes/
├── data/
├── data-raw/
├── inst/
│   ├── extdata/
│   ├── validation/
│   ├── templates/
│   └── metadata/
├── tools/
│   ├── static_validate.py
│   ├── check_example_coverage.R
│   ├── check_generated_rd_examples.R
│   └── validate_backends.R
├── ARCHITECTURE.md
├── STATE_OF_THE_ART.md
├── IMPLEMENTATION_SPEC.md
├── VALIDATION.md
├── LOCAL_VALIDATION.md
└── REFERENCE_AUDIT.md
```

---

## 16. Public API freeze rules

Before 1.0.0:

- arguments may evolve only with NEWS documentation;
- renamed arguments require a deprecation cycle where practical;
- object field changes require migration helpers or clear breaking-version notes;
- algorithm defaults must be versioned in metadata;
- threshold definitions must never change silently.

At 1.0.0:

- constructors and top-level function names become stable;
- output tables obtain documented minimum schemas;
- S7 class properties considered public are frozen or versioned;
- backend-specific differences are documented.

---

## 17. Scientific safeguards

1. **Indicator is not risk.**
2. **Meteorological drought is not automatically root-zone crop stress.**
3. **Disease-favorable weather is not automatically disease incidence.**
4. **Weather-based lodging is a proxy unless mechanistic plant/soil data are used.**
5. **ZARC comparison is not official ZARC reproduction.**
6. **A weighted sowing score is not created without explicit weights.**
7. **Missing years are not coded as no-event.**
8. **Temporal-resolution insufficiency must stop or downgrade a method explicitly.**
9. **Scenario bias adjustment must be trained without future-period leakage.**
10. **Uncertainty sources must remain visible rather than hidden in a single number.**

---

## 18. S7 adoption gate

S7 remains recommended for the four semantic specification classes if all of the following hold at implementation time:

```text
S7 remains on CRAN
minimum supported R version is compatible
package checks pass on current and oldrel R
serialization works for frozen package objects
S3 generic compatibility works for printing/inspection
no critical upstream breaking issue is open
```

If any gate fails, retain the public constructor signatures but implement equivalent validated S3 classes temporarily. This avoids tying the scientific API to the object-system implementation.

---

## 19. Implementation order within each release

For every version:

```text
1. registry/domain contract
2. constructor/validator
3. core algorithm
4. result object
5. print/summary/plot methods
6. analytical unit tests
7. golden tests
8. simulated known-truth tests
9. three agronomic examples
10. vignette block
11. static audit
12. runtime tests
13. R CMD build
14. freeze tarball
15. R CMD check --as-cran on the same tarball
16. archive checksums and logs
```

Static validation must never be reported as runtime validation.

---

## 20. Definition of done for this specification

This document is considered complete when it provides:

- a stable 22-function public API;
- implementation signatures for all 22 functions;
- input/output class contracts;
- selective S7 architecture and S3 result model;
- scientific validations;
- backend policy;
- equations/algorithms;
- corresponding `R/*.R` and test files;
- three agronomic examples per public function;
- unit-test requirements;
- introduction version for every export;
- data, vignette and simulation plans;
- release gates from 0.1.0 through 1.0.0.

The next engineering step is **version 0.1.0 implementation**, not further expansion of the API.


## 0.2.0 implementation note

The 0.2.0 source implements `AcrHazard`, `climaterisk_hazard()`, `climaterisk_balance()`, `climaterisk_extremes()`, and `climaterisk_probability()` according to the release map. Runtime validation is deferred to the final local validation cycle.


## Implemented 0.7.0 adapter contract

`climaterisk_stage(..., method="external", external=...)` accepts output from canonical tables, Rwofost, APSIM, DSSAT, PCSE, and AquaCrop. Numeric development indices require `stage_map(stage_id, development_min, development_max)`. Categorical stage labels accept an explicit named map or matching canonical labels. Daily state variables are imported when present.


## 21. Version 0.8.0 forecast-verification extension

### Public API

```r
climaterisk_forecast(
  forecast,
  observed,
  case = "case_id",
  member = "member",
  event = "occurred",
  observed_event = "observed",
  group_by = NULL,
  reference = c("leave_one_out_climatology", "climatology"),
  fair = TRUE,
  reliability_bins = 5L,
  roc_thresholds = NULL,
  decision_thresholds = seq(0, 1, by = 0.1),
  cost_loss = NULL,
  conf = 0.95,
  min_cases = 10L
)
```

### Input contract

`forecast` is a long member-level binary event table. `observed` contains one
verifying binary event per case and stratum. The event semantics must already
encode crop/cultivar, hazard, phenological stage, sowing date, and forecast lead
as applicable.

### Output

S3 `acr_forecast` with:

```text
probabilities
scores
reliability
roc
calibration
decisions
definitions
diagnostics
provenance
```

### Equations

For member count \(m\), event-member count \(k\), probability \(p=k/m\), and
binary observation \(o\):

\[
BS=(p-o)^2
\]

\[
BS_{fair}=(p-o)^2-\frac{p(1-p)}{m-1}, \quad m>1
\]

\[
BSS=1-\frac{\overline{BS}_{forecast}}{\overline{BS}_{reference}}
\]

The default reference probability for case \(i\) is leave-one-out climatology:

\[
p_{clim,-i}=\frac{\sum_j o_j-o_i}{n-1}
\]

ROC AUC uses average ranks and therefore treats tied probabilities as half
correct discrimination. Reliability bins report Wilson intervals around
observed frequencies.

### Scientific safeguards

- unmatched forecast cases stop before scoring;
- duplicate members within a case/stratum stop before scoring;
- binary event definitions are not inferred from raw weather;
- small hindcast samples are flagged;
- fair Brier is only calculated when member count exceeds one;
- ROC AUC is `NA` when only one observed class is present;
- calibration intercept/slope are diagnostic and do not alter probabilities;
- economic value is unavailable without explicit cost and loss;
- forecast skill is never labeled as agronomic value automatically.

### Files

```text
R/forecast.R
man/climaterisk_forecast.Rd
tests/testthat/test-forecast.R
inst/examples/climaterisk_forecast.R
vignettes/v17-seasonal-hindcasts.Rmd
vignettes/v18-probabilistic-verification.Rmd
inst/extdata/acr_demo_hindcast.csv
inst/extdata/acr_demo_hindcast_obs.csv
```
