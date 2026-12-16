PhenotypeTemplates
==================

[![Build Status](https://github.com/OHDSI/PhenotypeTemplates/workflows/R-CMD-check/badge.svg)](https://github.com/OHDSI/PhenotypeTemplates/actions?query=workflow%3AR-CMD-check)

PhenotypeTemplates is part of [HADES](https://ohdsi.github.io/Hades/).

Introduction
============

Generates a set of candidate cohort definitions for a phenotype from concept
sets grouped by clinical role and a structured clinical context (clinical
course, care setting and expected evidence). The variants can be generated
with CohortGenerator and compared to choose a final definition.

Used by [Pegasus](https://github.com/OHDSI/Pegasus), and usable on its own.

Example
=======

```r
library(PhenotypeTemplates)

context <- read.csv(system.file("examples", "clinical_contexts.csv", package = "PhenotypeTemplates"))
validateClinicalContext(context)

cohorts <- buildPhenotypeTemplates(
  conceptSets = list(I = myDiseaseConceptSet, T = myTreatmentConceptSet),
  phenotypeLabel = "Rheumatoid arthritis",
  config = context[1, ]
)
```

See `vignette("clinical-context-to-phenotype")` for the clinical context
fields, concept set buckets and the cohort variants produced.

Building PheValuator cohorts
============================

`extras/XSpecFromPegasus/BuildXSpecCohorts.R` builds the cohorts PheValuator
needs from the concept sets that Pegasus stores for a phenotype. It writes one
xSpec and one prevalence cohort definition (JSON) per phenotype. Run it from
the project root with `Rscript extras/XSpecFromPegasus/BuildXSpecCohorts.R`;
phenotypes, paths and switches are set at the top of the script.

1. **Extract.** The concept sets of each phenotype are read from the Pegasus
   database and grouped into the buckets I (condition of interest), T
   (treatment), A (alternative diagnosis) and D (diagnostic evidence). D is off
   by default (`includeDiagnostic`) because tests without result values are not
   specific.
2. **Review.** For every concept set, the LLM (Gemini through `Helios::chat_jnj_gemini`,
   key `genai_gemini_key`) rates each item against the phenotype's
   clinical definition from `ClinicalDefinitionMetadata.csv` (definition,
   rationale, clinical course, care setting). Items rated "Specific and good",
   "Specific enough" or "Good exclusion" are kept; the rest are dropped. An item
   is judged by its full scope, so a broad concept whose descendants are mostly
   off-target is rated Weak and dropped. The
   prompts are in `extras/XSpecFromPegasus/prompts` and can be edited. Results
   are cached in `llm_cache`, so reruns do not call the LLM again.
3. **Manual overrides (off by default).** If `overridesFile` is set, the file
   drops whole concept sets or adds concepts, each with a reason, so manual
   clinical decisions are reproducible. See `manual_overrides_example.csv`.
4. **Find missing concepts.** A second LLM prompt (`prompts/suggest.txt`) looks
   at the kept and dropped items of a bucket (T by default,
   `newConceptBuckets`) and proposes narrow concept sets that are missing, each
   with a name and a clinical description. It proposes nothing when the bucket
   is already adequate.
5. **Create them with Phenelope.** Each proposal is passed to
   [Phenelope](https://github.com/OHDSI/Phenelope) (`createConceptSet()`), which
   searches the vocabulary and uses an LLM to approve concepts. This needs a
   vocabulary database, a schema with write access (`tempEmulationSchema`) and
   access to the Hecate search service (only search terms are sent).
6. **Review and add.** The Phenelope concepts are reviewed with the same prompts
   as step 2 and the kept ones are added to the concept sets of that bucket.
7. **Merge and build.** The kept items of each bucket are merged into one
   concept set (duplicate concepts are removed, and an exclusion is dropped when
   its set kept no included item or another set includes the same concept).
   The script then builds
   - the xSpec cohort from I, T and A (D if enabled) with `buildXSpecCohort()`.
     It indexes on I and includes a person with either the first-ever I plus
     repeat I occurrences in the window (index date for acute, 14 days before
     for chronic), or the first-ever I (same window) together with a T
     occurrence on the index date. It excludes patients with an A
     diagnosis. The domain tables queried (condition, observation,
     drug, procedure, device, measurement) follow the domains of the concepts
     in each set, and every domain found is used wherever the set is used, and
   - the prevalence cohort from the reviewed I set with `buildPrevalenceCohort()`,

   and writes both as JSON with Capr, together with the reviewed items
   (`02_items_reviewed.csv`) and `summary.md`.
8. **Deploy to Atlas (off by default).** With `deployToAtlas <- TRUE`, every cohort
   built in the run is created in Atlas through `ROhdsiWebApi`, or updated if a
   cohort with the same name exists. The WebAPI URL is read from the `baseUrl`
   environment variable, authorization is Windows (the internal WebAPI needs the
   `webapi-3.0` branch: `remotes::install_github("OHDSI/ROhdsiWebApi@webapi-3.0")`), and names look like
   `[PheValuator] anaphylaxis_xspec_acute [Automatic]` (`atlasNamePrefix`, `atlasNameSuffix`). The Atlas ids are written to `atlas_cohorts.csv`.

Installation
============

Requires R (>= 4.1.0) and Java. See the
[HADES R setup](https://ohdsi.github.io/Hades/rSetup.html), then:

```r
remotes::install_github("OHDSI/PhenotypeTemplates")
```

User documentation
==================

Documentation can be found on the [package website](https://ohdsi.github.io/PhenotypeTemplates/).

Support
=======

- Developer questions and comments: [OHDSI Forums](https://forums.ohdsi.org/c/developers)
- Bugs and feature requests: [GitHub issues](https://github.com/OHDSI/PhenotypeTemplates/issues)

License
=======

PhenotypeTemplates is licensed under Apache License 2.0.
