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
