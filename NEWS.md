# northernDisturbance 0.0.1

* Package skeleton and continuous integration.
* Feature schema: `newFeatures()`, `addFeatures()`, `setStatus()`,
  `queryFeatures()`, `featureGeoms()`, `validateFeatures()` and
  `validateOverrides()`.
* Registries: `registry()`, `registryKeys()`, `registryColumns()`,
  `validateRegistry()`, `variantChain()`, `resolveZoiRules()` and
  `sampleZoi()`, with CSVs in `inst/registries/` (seed rows for the Bathurst
  CLDF study area, framework and herd, and the five GNWT sources; the other
  registries are header-only). Thresholds are a registry of their own, one row
  per framework, unit and tier.
* Source adapters: `mapSourceTypes()`, `adaptCLDFFootprint()` and
  `adaptILC()` turn the GNWT CLDF footprint and ILC layers into typed
  features plus per-feature zone-of-influence overrides; `sourceAdapters()`
  and `runAdapters()` dispatch layers through the sources registry's
  `adapter` column (`<function>:<argument>`).
* Registry content: disturbance types, CLDF and ILC type maps, Bathurst CLDF
  plan zone-of-influence rules, and the plan's thresholds for the five range
  assessment areas, each row citing its source.
* Zone-of-influence priorities follow one scale, the hierarchy in CLDF
  Appendix B Table 3 (1 takes precedence). `adaptILC()` overrides keep the
  ILC `ZOI` but leave `priority` `NA` (the ILC `Priority` is GNWT's own
  scale), so the type rule's priority applies.
* typeMaps gains `defersToCodeClass`: a label such as `Highway Bridge` on a
  line whose `FCODE` maps to a type of that class (`road`) takes the code's
  type; every other disagreement still stops `adaptILC()`.
* Both adapters stop when a feature has a zone of influence but no priority
  from its override or its type's rule, and on missing or empty feature IDs.
  `runAdapters()` passes named `...` arguments to the adapters that take
  them. `validateRegistry()` rejects duplicate adapters and unknown
  `defersToCodeClass` values.
* Fixed `resolveZoiRules()` and `variantChain()`: the framework filter inside
  a data.table subset compared the column with itself, so rows of other
  frameworks leaked in.
* Influence zones: `featuresAtYear()` selects features on the landscape in a
  year; `buildInfluence()` buffers counting features by their zone of
  influence (per-feature override for the exact framework and variant, else
  the sampled rule width), dissolves by type and gives overlaps to the lower
  priority number, so per-type areas sum to the area of the union. It stops
  on types with no rule, zones with no priority, override priorities that
  differ from their type's, lines or points with no width, and geometry not
  in `ESRI:102002`. Buffers use `quadsegs = 30` by default. Invalid
  geometries are repaired with `terra::makeValid()` (with a message), and
  overrides follow the variant chain like rules (most specific wins).
* `validateFeatures()` rejects empty geometries, naming their featureIDs.
* Reporting: `unitMetrics()` clips influence zones to reporting units and
  returns frameworkMetrics rows (a total per unit, 0 for an empty unit, and
  per-type contributions that sum to it); `assignTier()` fills plan tiers
  from the thresholds registry and `calibrated` from the frameworks registry.
* Thresholds registry: new logical column `upperInclusive`. The Bathurst
  plan (2019, Tables 3 and 4) words the tiers "< L", "L - U", "> U", so both
  boundary values are Cautionary (`upperInclusive` TRUE on Cautionary rows).
* Recovery: `parseRecoveryRule()` (grammar of the disturbanceTypes
  `recoveryRule` column: empty, `fixedAge:<years>`, `linear:<years>`, checked
  by `validateRegistry()`) and `ageFeatures()` (sets `recovery` and moves a
  fully recovered feature to status `recovered`). `checkRegistryOverrides()`
  is now exported here (modules had five copies).
* ECCC boreal framework (percent disturbed): `adaptECCC()`,
  `ecccReferenceMetrics()`; `buildInfluence()` takes `year` and applies the
  frameworks row's `fireTreatment` (`merged:<N>` window), `bufferRule`
  (`uniform:<M>`) and `mergeRule` (`unionFire`); `unitMetrics()` writes
  `humanDisturbedPct`, `fireDisturbedPct` and `totalDisturbedPct` for
  `percentDisturbed` frameworks; thresholds gain a `metric` column and
  `assignTier()` tiers every metric that has a ladder. New registry rows:
  `nt1Boreal`, six `ecccXxx` sources, type `fire`, framework `ecccBoreal`,
  its zone rules and the NT1 35 percent thresholds. The `eccc` typeMaps rows
  wait for a live read of GNWT layers 181 and 182.
* Tier eligibility: new registries `unitSets` and `frameworkUnits`; thresholds
  are keyed by `framework, unit, metric, tier` (an override of one metric's
  ladder no longer replaces another's); `studyAreas` has `extentSource` and
  `unitSets` in place of `unitsSource` and `unitField`, which `frameworks`
  drops. `assignTier()` tiers a plan total row only where `frameworkUnits`
  marks its framework, unit set and metric `tiered` (new arguments
  `frameworkUnits`, `units`, `role`, all defaulted); a tiered row without a
  ladder is an error, an untiered row stays `NA` whatever ladders exist.
  `registry()` and `validateRegistry()` check `frameworkUnits` and `studyAreas`
  unit-set references against the effective unitSets (argument `unitSets`);
  `assignTier()` rejects reporting units with a missing or undefined set, and
  `cldfReferenceMetrics()` accepts only `totalDisturbanceKm2` tier labels.

## Method inheritance and metric groups

* `frameworkMethod()` (replaces the internal `frameworkRow()`) reads a
  variant's method with `metric`, `bufferRule`, `mergeRule`, `fireTreatment`
  and `specialFun` inherited along the variant chain; `methodVerified` is the
  variant's own and `zoiScale` is 1 until Task 16 adds the column.
* `frameworks$calibrated` is renamed `methodVerified`; the shipped
  `bathurstCLDF` and `ecccBoreal` plan rows are `FALSE` until the method is
  checked against the primary document. `assignTier(role = )` (default
  `"forecast"`) sets the output `calibrated` to `methodVerified` and variant
  `plan` and role `reference`; nothing is calibrated by default.
* `disturbanceTypes` gains `metricGroup` (`human` or `fire`). The fire window,
  `unionFire` precedence, percent metrics and the uniform check group by it
  instead of `class == "natural"`. A counting type absent from
  `disturbanceTypes` stops `buildInfluence()`.
* `parseFireTreatment()` is the one parser of `fireTreatment` (`separate` or
  `merged:<1 to 200>`), used by `validateRegistry()` and `buildInfluence()`.
  Under an explicit `separate`, fire features are dropped before rule
  matching, with a message; an unresolved (`NA`) treatment keeps fire with no
  window. `unitMetrics()` percent reporting and `buildInfluence()` share one
  check that every type has a declared `metricGroup`.
* `uniform:<M>` is checked per feature: the effective distance (rule or
  override) of every human feature must be M and of every fire feature 0.
* Registry overrides may be partial rows (key columns required; absent columns
  come from the shipped row; present columns are taken as given, `NA`
  included; a new key needs every column).
* `streamSeed()` and `withStream()` for named random-number streams.
* `assignTier(unitSets = NULL)` is the same as the default; the one effective
  unitSets table is validated before it checks `frameworkUnits` and `units`,
  as `validateRegistry()` does for `frameworkUnits` and `studyAreas`.
* ECCC dates and fire (Task 21): `adaptECCC()` reads dates strictly (a blank
  `Year_added` falls back to `HDYR` per feature and only there; a nonblank
  value that is not a whole year from 1900 to the current year stops the call,
  naming IDs and values). New feature column `yearBasis` (`onset`, `detection`,
  `vintage`, `NA`). Layer 103 gives `fireSnapshot` features dated at the
  source vintage (`sources$coverageEnd`) with the raw period in `sourceDate`;
  layer 109 is `adaptECCCFireHistory()`. The sources registry gains
  `coverageStart`, `coverageEnd` and `fireKind` (empty until read from the
  live layers). `checkFireInputs()` (called first by `buildInfluence()`, which
  gains `fireYear`, `sources`, `selectedSources` and `allowProvisionalFire`)
  stops on fire the selected sources do not cover.
* Task 21 fix round: `buildInfluence()` requires `sources` under `merged:<N>`
  when `x` has fire or `selectedSources` is given; the fire adapters accept
  zero-row layers; `fireKind` must match the fire adapter (`adaptECCC:fire`
  snapshot, `adaptECCCFireHistory:fire` annual); fire coverage and snapshot
  vintages must be whole years from 1900 to the current year; feature objects
  from before `yearBasis` are upgraded at the entry points; `sourceDate` keeps
  the raw period.
* Task 21 fix round 2: the shipped fire sources keep their `fireKind` whatever
  an override does to their adapter field; `checkFireInputs()` no longer
  upgrades the feature schema; the snapshot `sourceType` stays trimmed.
* Task 21 fix round 3: a source's (key, adapter, fireKind) must be an allowed
  combination; swapping the shipped fire adapters and kinds is rejected.
* Task 20: which features a framework counts is data. `sources` gains
  `inventory` and `coverageGroup`; `frameworks` gains `countsInventories` and
  `countsOrigins` (inherited by `frameworkMethod()`). `checkInventories()`
  keeps counted inventories and origins, stops on an observed feature from an
  unknown source and on two inventories of one coverage group (for example the
  CLDF footprint and the ILC), and lets inventories of different groups
  combine. `buildInfluence(sources = )` runs it first, and `checkFireInputs()`
  now refuses two fire inventories only within one coverage group.
* Task 20 fix round 1: `buildInfluence()` without `sources` stops when features
  carry a `source` (it cannot tell alternative inventories apart); the fire
  sources checked are taken from the input before inventory filtering; the
  shipped fire layers must stay in distinct inventories of one coverage group
  under any registry override.

## Derived status (Task 19)

* Status is derived, not stored. `statusAt(x, year, types)` is the one reader
  of what a feature was in a year: presence, status, effective type,
  `entryYear`, `closedYear`, `recovery`, `recoveredYear` and `clockStarted`.
  It is vectorised (a replay only for features with transitions or an
  expiry) and does not validate `x`.
* `disturbanceFeatures` gains a `transitions` table (`transitionColumns()`:
  `featureID`, `year`, `status`, `type`, `source`). `setStatus(x, featureID,
  status, year, type = NA, source)` appends to it: it never changes the
  baseline row or `yearOff`, refuses `recovered`, resurrection after a removal,
  a year before entry and two different transitions in one year, and is a
  no-op on an identical retry. `queryFeatures()` keeps the transitions of the
  kept features and filters `status` on `statusAt()` (with `year`).
  `mergeFeatures()` (exported) replaces the internal `combineFeatures()`.
* The `recovery` attribute column is removed; `status` is the baseline status
  at load. `validateFeatures(upgrade = TRUE)` brings an older object to the
  current schema (empty transitions, no `recovery`, `NA` `yearBasis`); a row
  stored recovered with a `yearOff` by the old ageing stops it, naming the
  features. `ageFeatures()` is removed.
* `parseRecoveryRule()` needs an anchor: `fixedAge:<N>@yearOn|@closed`,
  `linear:<N>@yearOn|@closed`. `@closed` starts at an observed or scheduled
  closure only, never at `yearOn`.
* `disturbanceTypes` gains `inUse` (`FALSE` for `mineClosed` and `remediation`,
  which read `inactive`) and `operatingLife` (`fixedLife:<N>` or
  `fixedLife:<N>><newType>`, parsed by `parseOperatingLife()`; all empty), the
  life of a simulated feature.
* `buildInfluence()` requires `year`, takes the whole object (no prefilter),
  reads status with `statusAt()` (fire features at the fire year), applies
  `countsStatus` as a join, applies a feature override only while the feature
  keeps its baseline type, and no longer re-validates `x`. `featuresAtYear()`
  is a presence filter with the same rule.
* Shipped `plan` zone-of-influence rules count `active|inactive|recovered`, so
  an ECCC `mineClosed` feature still counts.
* `checkRegistryOverrides()` rejects duplicate, empty and `NA` registry names.
  Public years are whole numbers from 1 to 9999.
* Task 19 fix round 1: a planned feature enters at its first effective
  activation; a status-only `active` after an operating-life expiry takes back
  the pre-expiry type, while `active` on an explicitly set `inUse = FALSE` type
  is refused ("needs type ="); transitions and operating lives may not cross
  the fire group; the recovery year is bounded to 9999; a recovery clock never
  starts before the type that carries the rule, and a re-cut restarts an
  `@yearOn` clock; `buildInfluence()` refuses a rule that can never count an
  `inUse = FALSE` type; the legacy stops (recovered or removed rows with a
  `yearOff`) apply to every legacy schema; a feature loaded recovered has
  recovery 1; `setStatus()` takes `types` and checks types at write time.
* Task 19 fix round 2: the "rule can never count" stop checks every rule of
  the variant on the first call, whatever the year; the transition rules
  (active on a type not in use, fire-group crossing) always run, in
  `validateFeatures()`, `mergeFeatures()` (new `types`) and `buildInfluence()`,
  with the shipped registry when no full table is given; a status-only
  reactivation in the expiry year no longer moves a `@yearOn` clock.
* Generator translation: the `generatorMaps` registry, `featuresToDisturbanceList()`
  (features in a year, by effective type, clipped to the study area, as the
  anthroDisturbance_Generator `disturbanceList`) and `disturbanceListToFeatures()`
  (the new features of one generator step, from the `generatedThisStep` marks;
  raster-mode layers are refused).
* `featureEventsToTransitions()` validates a table of dated events (setStatus and
  replaceType rows, exact IDs or `prefix*`, with `expectType`) for a whole run and
  returns the transitions in application order. Apply a schedule with
  `applyFeatureEvents()`, not row by row with `setStatus()`.
* `applyFeatureEvents()` appends a validated event schedule in one step; events are
  validated on the complete schedule and returned in application order.
* `accountedArea()` is the one implementation of the generator's area accounting
  (per-feature clipped buffers summed across features, or unclipped footprints, with
  the clipped union published beside it). `observedRates()` gives, per generator
  class, the gross added exposure of features entering in `(years[1], years[2]]` in
  the generator's units (percent of the study area per year), with departed area, the
  missing-year share and the per-`yearBasis` exclusions.
* GNWT 2019 boreal range planning framework (`gnwtBoreal2019`): human disturbance
  tiers and total disturbance limits for the five NWT regions, transcribed from the
  published document with printed page numbers. Its fire window is 41 calendar years
  (`merged:41`, as the document counts 1977-2017). `countsInventories` is empty and
  `methodVerified` `FALSE` until the project chooses its inventories; a run stops
  before then. The `sources` registry gains `checksum` (SHA-256) and `accessed`
  (`YYYY-MM-DD`), so a new source row in an override table must carry both.
* Fix: `checkFireInputs()` now requires a `snapshot` fire source to cover the
  fire window exactly. Before, only the vintage was checked, so a 1985-2024
  snapshot passed `merged:41` at fire year 2024 although that window needs
  1984. A missing `coverageStart`, a later one (years missed) or an earlier one
  (older fire that cannot be trimmed) now stops the call;
  `allowProvisionalFire` covers annual sources only.
* The Bathurst CLDF plan method is checked against the 2019 plan and its Appendix B:
  `bathurstCLDF`/`plan` has `methodVerified` `TRUE`, so `assignTier(role = "reference")`
  gives `calibrated` `TRUE` for it. Forecasts stay uncalibrated.
* zoiRules `countsStatus` takes `none` as a whole value: the type never counts in that
  variant. `buildInfluence()` drops its features with a message giving the number per
  type, and neither it nor the adapters ask for a priority. A child variant inherits
  `none` unless it lists its own row for the type.
* Cutlines (ILC code `SL`, type `ilcCodeSL`) do not count in `bathurstCLDF`/`plan`: the
  plan and Appendix B do not list them. Before, one such line stopped the build. The ILC
  label `Cutline` is now mapped.
* The live ILC layers now run through the Bathurst plan. The seven missing `ilc` line
  labels are mapped to the types of their codes, and every human type has a rule in
  `bathurstCLDF`/`plan`; before, one feature of a type without a rule stopped the build.
  * `unknown` counts like `misc` (1 km): Appendix B's class is "miscellaneous/uncertain".
  * `bridge`, `cutline`, `forestry`, `geotechnical`, `oilGas`, `other`, `recreation`,
    `research` and `seismic` have no class in Appendix B: `countsStatus` `none`.
  * `trail` is `none`: Appendix B names trails as linear features but gives them no class,
    width, zone or rank.
  * `remediation` is `none`, with a known gap: past mines under remediation belong to
    Appendix B's past-mine class and need corrections per record.
* `adaptILC()` fills a missing (or 0) `LinearWidth_m` with twice the `half_width` of the
  same record, and stops on a line with neither whose type has no `defaultWidthM`.
* `arcgisLayer()` reads layers whose pages or records are too large for one response. A page
  that fails is split down to single records. A record that fails alone is asked with its
  coordinates rounded to 8, 7 or 6 decimals of a degree, within ten minutes in all; a
  message gives its ID, the decimals and the estimated shift (about 1 mm, 1 cm, 10 cm).
  It stops if the rounded geometry is empty, of another type, or collapsed, or if the
  record still fails. Refused requests stop at once.
* `arcgisLayer()` asks for records by object ID, from the layer's own list, and no longer by
  position. A page with a record missing, added or repeated stops the call; before, only
  the total was checked.
* Fixed: `adaptILC()` took `YearOffOrChanged` as the first year every feature is absent.
  It is 2025 on every `Current` ILC record, so an ILC run for 2025 or later returned 0 km2
  without an error. Adapt saved ILC features again from their layers.
  * `Version` is now a required field. A Current record has no `yearOff`. A `Historic`
    (retired) record is counted from `YearOnLandscape` to `YearOffOrChanged`, both
    included (before, not in its last year). Nothing is dropped, whatever the
    `HistoricReason`.
  * This reading of the fields is inferred from the data; GNWT defines neither.
  * The call stops on an unknown `Version`, a layer with no Current record, a Historic
    record with no `YearOffOrChanged`, and a `YearOnLandscape` outside 1900 to the
    inventory year. That year is the one `YearOffOrChanged` the Current records of both
    layers state; none or several stops the call. -999 is undated. Messages count retired
    and undated records.
* `observedRates()` stops on a retired ILC record that starts or ends in the period and
  whose type has a generator class: why GNWT retired it is not known to be a change on
  the land, so its end may be no departure.
* Fire held at one year is repaired and dissolved once. `prepareFire()` takes the arguments
  of `buildInfluence()`; give its result as `fire` to `buildInfluence()` and
  `unitMetrics()` in every report year. The percentages are those of a call without it,
  with no shape simplified. The object is for one framework variant, fire year and window,
  and holds a digest of the exact shape of each fire; both functions stop on any other
  fire. With `units`, the fire in each unit is measured once as well. Only for framework
  variants with mergeRule `unionFire` and metric `percentDisturbed`. Calls without `fire`
  work as before. `digest` is a new import (`reproducible` already needs it).
* `unitMetrics()` gives no warning when zones and units of a percent metric do not overlap.
* `arcgisLayer()` reads layers that hold records without geometry (ecccHumanLines,
  layer 181: 8 of 30,178). Such records are taken out of each page before terra reads it,
  because terra dropped every real feature of a page that mixed them. They are left out
  with a message giving their number and object IDs, and the count check is features read
  plus records left out against the server's count. A layer where no record has geometry
  stops.
* Fire coverage: the sources registry gives 1985 to 2024 for the 40-year fire layer
  (`ecccFire40`). `adaptECCC()` stops if the period that the layer's records state
  (`FIRE_YR_PD`, all records together) differs from the registered one, so an older or newer
  copy of the layer cannot pass for it. The yearly layer (`ecccFireHistory`) states no
  coverage; the registry gives 1965 to 2024 as the project lead's assumption: no year is
  missing altogether, though not every fire is mapped. Fire years outside it still stop.
* NT1 human disturbance from the best current data. Both boreal frameworks count ECCC's
  2020 mapping (`ecccHuman2020`) plus the new inventory `ilcAfterECCC`: the Current records
  of GNWT's Inventory of Landscape Change that start later.
  * The new sources `ilcLinesAfterECCC` and `ilcAreasAfterECCC` read the two ILC layers with
    the new `adaptILCAfterECCC()`. The cut-off is the `coverageEnd` (2020) of ECCC's sources
    in the registry. Undated and retired records are left out, with a message. A later start
    year is often the year of imagery or data entry, not of building.
  * A run selects one of three cases by its `sources`: ECCC plus `ilcAfterECCC`, ECCC alone,
    or the whole ILC alone.
  * ECCC, the whole ILC and the CLDF footprint are now alternatives: one coverage group,
    `humanNT` (before, `bathurstNT` and `ecccHuman`). ECCC with the whole ILC stops under a
    boreal framework. Before, the ILC was left out with a message.
  * `checkInventories()` also stops on `ilcAfterECCC` without counted features of each ECCC
    layer.
  * A registry override can no longer give a shipped human source another inventory, or put
    the human alternatives in different coverage groups. The fire layers had that rule.
  * `adaptECCC()` needs `HDYR` on every human record, equal to the registered `coverageEnd`.
    Coverage years of every source must be between 1900 and the current year.
  * `sourceInventories()` is exported: it gives the inventory of a feature's `source`.
* `gnwtBoreal2019`/`plan` has its `countsInventories`, so it runs as shipped.
  `methodVerified` stays `FALSE`.
* ILC trails and cutlines (types `trail` and `ilcCodeSL`) do not count in the boreal
  frameworks, which count disturbance visible on Landsat at 1:50,000. That trails and
  cutlines are not visible there is our inference from the records, not a rule of either
  framework (evidence in `zoiRules.csv`).
* The `Class` labels of the live ECCC layers are mapped (typeMaps family `eccc`), so
  `adaptECCC()` reads them without an override.
* Corrections of single source records are data: the new registry `recordCorrections`
  (`sourceKey`, `sourceID`, `field`, `value`, `source`, `evidence`) lists records that the
  type mapping gets wrong (see `?recordCorrections`). Every adapter applies them itself, once
  a record's ID and mapped type are known and before any decision that depends on the type
  (ILC label and code agreement, line widths, zone rules and priorities, which zone the source
  supplies), so the adapters return corrected features whether called directly or through
  `runAdapters()`. The adapters take `corrections` (`NULL`: the shipped registry) and `types`.
  `runAdapters()` checks `corrections` once for the build, hands that checked copy to every
  adapter and returns a new table with `nFeatures` and `usage` per row (`applied`,
  `noFeatureRetained`, `sourceNotInBuild`), with one message for the unused rows. The table is
  checked at the start of every adapter call and build, also when every layer is empty. It
  matches the argument names of the sources registry as a call of the adapter would. An
  adapter called on its own checks and uses the `corrections` it is given, also while a build
  runs; the package keeps no state between calls.
* A row applies to every feature of its record: its `sourceID` in the sources of one
  **record namespace**, a new column `recordNamespace` of the sources registry (empty, or
  only white space of any kind, Unicode spaces included: the source's own key; only a name, so no source of that key need be in the catalog).
  `ilcLinesAfterECCC` and `ilcAreasAfterECCC` hold the records of `ilcLines` and
  `ilcAreas`, with the same UID. Within one layer an adapter gives an ID one
  feature.
* `field` is `type` for now (`correctionFields()`); a field and its checks are one handler.
  Where a correction changes the type, the zone the source record supplies for the old type
  is not used; a row that confirms the type keeps it. Two rows for one record and field,
  an unknown `sourceKey` in a table given by the caller, an unknown type and a change of
  metric group stop the call, naming the rows. A shipped row whose source is not in the
  build's sources registry (no source of its namespace) is unused, and its value is not checked.
* The features get a column `corrected`, naming the fields a correction set (`NA` if none).
  An object without it is upgraded with `NA`, without the checks of the older lifecycle
  schema. **Features built before this version carry no correction: build them again from
  their layers.**
* First correction: ILC area 1002082, the Tundra Gold Mine site, is `mineClosed`, not
  `remediation` (CLDF App. B puts past mine sites under remediation in MINE_PAST).
* Threshold crossings across replicates:
  * `tierOf(value, ladder)` exports the boundary rule: the tier of each value on the
    thresholds of one framework, unit and metric, honouring `upperInclusive`. It and
    `assignTier()` call the same internal helpers (ladder checks, then value placement);
    `assignTier()` gives the same tiers and messages as before.
  * `collectMetrics(dir, scenario, expected, units)` reads each replicate
    `<dir>/<scenario>/r<k>/` (`manifest.csv`, `frameworkReport/frameworkMetrics.csv`,
    `DONE`). `expected` is a function of the replicate returning its whole current
    manifest. It must have the fields the scenario runner always writes (`row.scenario`,
    `replicate`, `ndRef`, `formatVersion`, `runSeed`, `row.start`, `row.end`,
    `row.reportInterval`; present as `NA` is not missing) and name the replicate.
    * A status, and the call goes on: `failed` (not run; no `DONE`; `manifest.csv`
      missing or malformed, a ragged record included; no `frameworkMetrics.csv`; refused
      by a caller's `check`), `stale` (a manifest name in one and not the other, or a value
      that differs), `complete`, or `unexpected` (a folder outside the expected
      replicates). Only complete replicates contribute metrics.
    * The call stops on an `expected` that is not such a function, and on a complete
      replicate whose `frameworkMetrics.csv` is unreadable, has other columns, has a
      record the reader discards or warns about, holds rows of another scenario or
      replicate or a non-finite value, or does not fit the report grid.
    * The report grid comes from the manifest and the reporting units, never from the
      rows: the years of the schedule (`row.start`, `row.end`, `row.reportInterval`) or
      `years`; the variants of `row.frameworks` with their effective metric
      (`frameworkMethod()`, so a child variant inherits it); the reporting units of the
      study area's unit sets that `frameworkUnits` lists per framework. As in the report
      writer, a framework needs one unit; a unit set may give none. Required rows (`type`
      `NA`) must fill it with one row each; contribution rows may be any subset of it,
      unique on the full key with the `type`. With `fireTreatment` `none` the fire and
      total percent rows are dropped and not required.
  * `annualTiers()`, `tierCrossings()` and `tierOccupancy()` take the `collectMetrics()`
    result, which carries the report's units, or a metrics table with `units` given:
    the units decide a unit's unit set, so they are never optional.
    `annualTiers()` tiers the metrics through `assignTier()` (its eligibility from
    `frameworkUnits`, the thresholds registry as ladders) and stops where a tier the run
    wrote differs. `tierCrossings()` returns the first year each replicate reaches each
    tier (a jump crosses every tier between) together with that annual history;
    `crossingSummary(crossings, years, status)` gives the share of the replicates at risk
    that ever crossed (`NA`, never 0, when none is at risk) and the share at or above in
    each year, and stops if the crossings and history disagree or `status` repeats a
    replicate; `tierOccupancy()` gives the share in each tier per year. Tier orders are
    the ladder's own numbers. These are shares of replicates, not probabilities.
    `forecastCoverage` is optional (`NA` when not given) until the coverage table exists.
* Zone-of-influence sensitivity:
  * The frameworks registry has a column `zoiScale`, the variant's own factor on every
    zone width (never inherited; empty is 1; it must be a finite number above 0).
    `frameworkMethod()` returns it. A new override row may omit it and gets 1, so
    custom tables written before the column still work.
  * New shipped variants `zoiHalf` (0.5) and `zoiDouble` (2) of `bathurstCLDF` and
    `ecccBoreal`, children of `plan` with `methodVerified` `FALSE` and no zoiRules rows
    of their own. Half and double are arbitrary bounds for a sensitivity check, not a
    method; their rows are never tiered.
  * `variantZoiRules()` gives the rules `buildInfluence()` uses: resolved, one draw per
    seed on the unscaled range, then `zoiM`, `zoiMaxM` and `zoiUsedM` times `zoiScale`.
    A ranged rule of 1000 to 2000 m under a scale of 2 reads 2000 to 4000 m, and its draw
    is exactly twice the unscaled draw with the same seed.
  * `buildInfluence()` scales the chosen width (feature override or rule) before adding
    the footprint half-width: a 3000 m override under `zoiHalf` buffers a line by 1500 m
    plus its half-width. Under `uniform:<M>` the widths must equal M times the scale (an
    ECCC line gets 1000 m under `zoiDouble`); fire stays 0. Such frameworks take fixed
    widths only: a ranged rule of a counting type stops the call, before overrides
    are applied, so an override cannot stand in for a draw. `zoiUsedM` in the result is
    the scaled width.
  * Precedence of feature overrides: the child rule wins. An override inherited from a
    variant above the one whose zoiRules row applies to the feature's type is dropped,
    with a message counting them by type. A pure scaling variant (no rows of its own)
    keeps and scales the plan's overrides.
  * `hypotheticalTier()` gives, for rows of a variant under `plan`, the tier the same row
    would get on the plan's ladder through `assignTier()` (same eligibility and
    boundaries); `NA` for plan rows, ineligible rows and variants outside the plan's
    chain; framework and variant are matched as two columns. `tier` itself stays `NA`
    for every variant.
* Access-weighted potential seam (off unless a caller passes a weights table):
  * `validateAccessWeights()` checks a table with columns exactly `roadTypes`, `minKm`,
    `maxKm`, `weight`, `source`, `evidence`: `|`-separated road types of the
    disturbanceTypes registry (no empty, leading or trailing `|`), each type in one set
    only; per set, bands from 0 km with no gaps or overlaps (`minKm` included, `maxKm`
    excluded), the last ending at `Inf`; weights finite and at least 0; evidence never
    empty.
  * `accessPolygonBands()` gives each potential polygon a band, one row of the table:
    per set, the row its distance to the nearest road of the set falls in (0 where a road
    touches it, infinite where the set has no road); across sets, the row of largest
    weight, ties to the nearer road, then the first row. `accessPolygonWeights()` gives
    that row's weight. Roads of other types, such as winter roads under an
    all-season-only table, are ignored.
  * `accessBandTable()` gives one row per band (rows of equal weight stay separate). A
    band's available area is the planar area of the union of its polygons of the highest
    base rank in the layer, so overlaps count once and a band without top-rank ground is
    never drawn. Probabilities are normalised in log space over the bands with a weight
    and available area above 0, so an extreme weight on a band that cannot be drawn never
    erases one that can. Invalid (self-intersecting) polygons are repaired with
    `terra::makeValid()` before the union, for areas only.
  * `accessBandDraw()` draws one band per generator step with probability
    proportional to weight times available area (the `step`-th uniform of the stream
    `seed`, usually `streamSeed(runSeed, "accessBand")`) and promotes only that band's
    polygons of the global top base rank (`Potential = PotentialBase + 1`); every other
    polygon keeps its base rank, so fallback goes to free top-rank ground elsewhere
    before lower ranks. `PotentialBase` is added and reused by later calls. With no
    drawable band it keeps the base ranking and says so; it stops when the top rank is
    too large for `+ 1` to clear it. Not for origins the generator sites by
    probability (their weights are keyed by `Potential` value). Induced development is
    not modelled.
