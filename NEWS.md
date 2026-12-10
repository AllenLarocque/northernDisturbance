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
