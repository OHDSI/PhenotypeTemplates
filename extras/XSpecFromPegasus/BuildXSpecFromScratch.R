# Builds PheValuator cohorts WITHOUT Pegasus concept sets (v2). For T and A, an LLM first turns the description of the
# bucket into concrete, narrow concept set names, because Phenelope builds its
# search terms from the concept set NAME only. Each proposed set is created by Phenelope
# (https://github.com/OHDSI/Phenelope) and the sets of a bucket are merged. I is one Phenelope set built from the
# condition name and definition in ClinicalDefinitionMetadata.csv. There is no separate item review step.

# Configuration (paths are relative to the project root) ---------------------------------------------------------------
phenotypes <- c("Aortic stenosis", "Hypothyroidism", "Acute kidney injury", "acute myocardial infarction")
metadataFile <- "../phenotype_templating/extras/ClinicalDefinitionMetadata.csv"
outputFolder <- "output/xspec_scratch_v2_gemini"
includeT <- TRUE
includeA <- TRUE
maxSetsPerBucket <- c(T = 6, A = 8)

deployToAtlas <- TRUE
atlasBaseUrl <- Sys.getenv("baseUrl")
atlasAuthMethod <- "windows"
atlasNamePrefix <- "[PheValuator] "
atlasNameSuffix <- " [Auto-from-scratch v2]"

llmClient <- Helios::chat_jnj_gemini(
  model = "gemini-3.8-flash",
  credentials = function() keyring::key_get("genai_gemini_key")
)
vocabDatabaseSchema <- "vocabulary.v20260227"
tempEmulationSchema <- "scratch.scratch_ddymshyt"
vocabConnectionDetails <- function() {
  DatabaseConnector::createConnectionDetails(
    dbms = "spark",
    connectionString = sub(";*$", ";EnableArrow=0", keyring::key_get("databricks", "connection_string")),
    user = "token", password = keyring::key_get("databricks", "token"))
}

# Functions ------------------------------------------------------------------------------------------------------------
setLabels <- c(I = "Condition of interest", T = "Treatment", A = "Alternative diagnoses")

# The clinical definition sent to Phenelope for the condition of interest
bucketDefinition <- function(bucket, condition, definition) paste0(condition, ": ", definition)

# The role of each bucket, as given to the LLM that proposes concept set names
bucketRole <- c(
  T = paste("Treatment of condition of interest or treatment of complications of condition of interest which occur not later than a month after the condition of interest.",
            "This treatment is very specific to a condition of interest - no other disorders require such a treatment, or complications of any other disorders can't have this treatment.",
            "A treatment that is the standard antidote for a main cause of the condition of interest also counts as specific.",
            "Return fewer sets, or none, if no treatment is truly specific to this condition; do not fill the list with treatments that are also used for other conditions. Do not propose diagnostic procedures, imaging or tests, only treatments."),
  A = paste("Excluding diagnoses - the differential diagnosis of the condition of interest: other diagnoses or alternative causes that, as in a standard clinical textbook's differential diagnosis section, can present with the same symptoms or findings or explain the same picture.",
            "The goal is a very specific cohort, so it is acceptable to lose real cases. Do NOT propose diagnoses that are typical precursors of the condition of interest, i.e. that commonly come before it in the same patient (for example unstable angina before myocardial infarction), or general comorbidities and risk factors that merely accompany it."))
bucketItemType <- c(T = "procedures or drugs", A = "conditions (diagnoses only - never procedures, devices, drugs or a state that follows a procedure)")

chatStructuredWithRetry <- function(system, prompt, type, attempts = 15) {
  for (attempt in 1:attempts) {
    res <- tryCatch({
      llmClient$set_system_prompt(system)
      llmClient$set_turns(list())
      llmClient$chat_structured(if (attempt == 1) prompt else paste0(prompt, "\n(retry ", attempt, ")"),
                                echo = "none", type = type)
    }, error = function(e) {
      message("LLM attempt ", attempt, " failed: ", substr(conditionMessage(e), 1, 120))
      NULL
    })
    if (!is.null(res)) return(res)
    Sys.sleep(1)
  }
  stop("LLM failed after ", attempts, " attempts")
}

# The LLM turns the bucket role into concrete, narrow concept set names. Phenelope searches by the name only, so the
# name must be what a vocabulary search should find (one diagnosis, drug or procedure group per set).
proposeConceptSets <- function(ph, bucket, m, maxSets, cacheFolder) {
  f <- file.path(cacheFolder, sprintf("proposed_%s_%s.rds", gsub("[^A-Za-z0-9]+", "_", ph), bucket))
  if (file.exists(f)) return(readRDS(f))
  prompt <- paste0(
    "Condition of interest: ", m$condition_name, "\n", bucketRole[[bucket]],
    "\nClinical definition of the condition of interest: ", m$source_definition,
    "\nPropose up to ", maxSets, " distinct ", bucketItemType[[bucket]], ", return name and clinical description.",
    "\n'name' is the plain term a vocabulary search should match (a single diagnosis, procedure or drug group, not a sentence).",
    "\n'clinical_description' states what belongs in the set and what does not, and why it is specific to the condition of interest.")
  type <- ellmer::type_object(sets = ellmer::type_array(ellmer::type_object(
    name = ellmer::type_string(), clinical_description = ellmer::type_string())))
  res <- chatStructuredWithRetry("You are a clinical informatics expert curating OMOP concept sets.", prompt, type)
  sets <- utils::head(as.data.frame(res$sets, stringsAsFactors = FALSE), maxSets)
  saveRDS(sets, f)
  sets
}

phenelopeItems <- function(ph, bucket, index, name, definition, cacheFolder) {
  key <- gsub("[^A-Za-z0-9]+", "_", ph)
  f <- file.path(cacheFolder, sprintf("phenelope_%s_%s_%d.rds", key, bucket, index))
  if (file.exists(f)) {
    expr <- readRDS(f)
  } else {
    expr <- NULL
    for (attempt in 1:4) {
      expr <- tryCatch(
        Phenelope::createConceptSet(name = name, clinicalDefinition = definition, llmClient = llmClient,
                                    connectionDetails = vocabConnectionDetails(),
                                    vocabDatabaseSchema = vocabDatabaseSchema,
                                    tempEmulationSchema = tempEmulationSchema,
                                    cacheFolder = file.path(cacheFolder, "phenelope_work", sprintf("%s_%s_%d", key, bucket, index))),
        error = function(e) { message("Phenelope attempt ", attempt, " failed: ", substr(conditionMessage(e), 1, 120)); NULL })
      if (!is.null(expr)) break
    }
    if (is.null(expr)) { warning("Phenelope failed for ", ph, " (", bucket, "): ", name); return(NULL) }
    saveRDS(expr, f)
  }
  it <- jsonlite::fromJSON(expr, simplifyVector = FALSE)$items
  if (!length(it)) return(NULL)
  chr <- function(v) if (is.null(v)) "" else as.character(v)
  data.frame(
    phenotype = ph, bucket = bucket, concept_set_id = index, concept_set_name = name,
    concept_id = vapply(it, function(z) as.numeric(z$concept$CONCEPT_ID), 0),
    concept_name = vapply(it, function(z) chr(z$concept$CONCEPT_NAME), ""),
    domain_id = vapply(it, function(z) chr(z$concept$DOMAIN_ID), ""),
    vocabulary_id = vapply(it, function(z) chr(z$concept$VOCABULARY_ID), ""),
    concept_class_id = vapply(it, function(z) chr(z$concept$CONCEPT_CLASS_ID), ""),
    standard_concept = vapply(it, function(z) chr(z$concept$STANDARD_CONCEPT), ""),
    concept_code = vapply(it, function(z) chr(z$concept$CONCEPT_CODE), ""),
    is_excluded = vapply(it, function(z) isTRUE(z$isExcluded), TRUE),
    include_descendants = vapply(it, function(z) isTRUE(z$includeDescendants), TRUE),
    include_mapped = vapply(it, function(z) isTRUE(z$includeMapped), TRUE),
    stringsAsFactors = FALSE)
}

# Merges the sets of a bucket. An exclusion only makes sense relative to the set that contains it, so exclusions are
# dropped when their set has no included item or when another set includes the same concept.
mergeBucket <- function(kept) {
  if (is.null(kept) || nrow(kept) == 0) return(NULL)
  hasInc <- tapply(!kept$is_excluded, kept$concept_set_id, any)
  kept <- kept[!kept$is_excluded | hasInc[as.character(kept$concept_set_id)], ]
  inc <- kept[!kept$is_excluded, ]
  exc <- kept[kept$is_excluded & !(kept$concept_id %in% inc$concept_id), ]
  inc$include_descendants <- ave(inc$include_descendants, inc$concept_id, FUN = any)
  inc$include_mapped <- ave(inc$include_mapped, inc$concept_id, FUN = any)
  rbind(inc[!duplicated(inc$concept_id), ], exc[!duplicated(exc$concept_id), ])
}

toCaprConceptSet <- function(items, name) {
  if (is.null(items) || nrow(items) == 0) return(NULL)
  jsonItems <- lapply(seq_len(nrow(items)), function(i) {
    r <- items[i, ]
    list(concept = list(CONCEPT_ID = r$concept_id, CONCEPT_NAME = r$concept_name, DOMAIN_ID = r$domain_id,
                        VOCABULARY_ID = r$vocabulary_id, CONCEPT_CLASS_ID = r$concept_class_id,
                        STANDARD_CONCEPT = r$standard_concept, CONCEPT_CODE = r$concept_code,
                        VALID_START_DATE = "1970-01-01", VALID_END_DATE = "2099-12-31", INVALID_REASON = "V",
                        STANDARD_CONCEPT_CAPTION = c(S = "Standard", C = "Classification")[[
                          if (r$standard_concept %in% c("S", "C")) r$standard_concept else "S"]]),
         isExcluded = r$is_excluded, includeDescendants = r$include_descendants, includeMapped = r$include_mapped)
  })
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path))
  writeLines(jsonlite::toJSON(list(items = jsonItems), auto_unbox = TRUE), path)
  Capr::readConceptSet(path, name = name)
}

authorizeAtlas <- function(baseUrl = atlasBaseUrl, authMethod = atlasAuthMethod) {
  ROhdsiWebApi::authorizeWebApi(baseUrl = baseUrl, authMethod = authMethod)
}

# Creates the cohort in Atlas, or replaces the expression of the cohort that already has this exact name
deployCohortToAtlas <- function(jsonFile, name, baseUrl) {
  expression <- jsonlite::fromJSON(jsonFile, simplifyVector = FALSE)
  existing <- ROhdsiWebApi::getCohortDefinitionsMetaData(baseUrl = baseUrl)
  id <- existing$id[existing$name == name]
  if (length(id)) {
    definition <- ROhdsiWebApi::getCohortDefinition(cohortId = id[1], baseUrl = baseUrl)
    definition$expression <- expression
    ROhdsiWebApi::updateCohortDefinition(cohortDefinition = definition, baseUrl = baseUrl)
    message("updated Atlas cohort ", id[1], ": ", name)
    id[1]
  } else {
    ROhdsiWebApi::postCohortDefinition(name = name, cohortDefinition = expression, baseUrl = baseUrl)
    id <- ROhdsiWebApi::getCohortDefinitionsMetaData(baseUrl = baseUrl)
    id <- id$id[id$name == name]
    message("created Atlas cohort ", id[1], ": ", name)
    id[1]
  }
}

# Run ------------------------------------------------------------------------------------------------------------------
pkgload::load_all(".", quiet = TRUE)
dir.create(outputFolder, recursive = TRUE, showWarnings = FALSE)
cacheFolder <- file.path(outputFolder, "llm_cache")
dir.create(cacheFolder, showWarnings = FALSE)
meta <- read.csv(metadataFile, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
repairMojibake <- function(x) {
  y <- iconv(x, "UTF-8", "CP1252")
  Encoding(y) <- "UTF-8"
  ifelse(is.na(y) | !validUTF8(y), x, y)
}
meta[] <- lapply(meta, function(col) if (is.character(col)) repairMojibake(col) else col)

summaryLines <- "# xSpec cohorts with concept sets created from scratch by Phenelope\n"
builtFiles <- character()
allItems <- list()
for (ph in phenotypes) {
  m <- meta[tolower(meta$source_phenotype) == tolower(ph), ][1, ]
  if (is.na(m$condition_name)) { warning("No metadata for ", ph); next }
  course <- if (grepl("^TRANSIENT", m$clinical_course)) "A" else "C"
  buckets <- c("I", if (includeT) "T", if (includeA) "A")
  items <- lapply(setNames(buckets, buckets), function(b) {
    message("Phenelope: ", ph, " (", b, ")")
    if (b == "I") {
      return(phenelopeItems(ph, "I", 1, m$condition_name, bucketDefinition(b, m$condition_name, m$source_definition), cacheFolder))
    }
    proposed <- proposeConceptSets(ph, b, m, maxSetsPerBucket[[b]], cacheFolder)
    for (i in seq_len(nrow(proposed))) message(sprintf("proposed for %s (%s): %s", ph, b, proposed$name[i]))
    parts <- lapply(seq_len(nrow(proposed)), function(i) {
      phenelopeItems(ph, b, i, proposed$name[i],
                     paste0("Condition of interest: ", m$condition_name, "\n", bucketRole[[b]], "\n",
                            "This concept set: ", proposed$name[i], ". ", proposed$clinical_description[i]),
                     cacheFolder)
    })
    parts <- parts[!vapply(parts, is.null, TRUE)]
    out <- if (length(parts)) do.call(rbind, parts) else NULL
    # A holds diagnoses only: drop non-condition concepts
    if (b == "A" && !is.null(out)) out <- out[out$domain_id == "Condition", ]
    if (!is.null(out) && nrow(out) == 0) NULL else out
  })
  # A concept that is evidence for the condition (T) cannot also exclude it (A)
  if (!is.null(items$A) && !is.null(items$T)) {
    items$A <- items$A[!(items$A$concept_id %in% items$T$concept_id[!items$T$is_excluded]), ]
    if (nrow(items$A) == 0) items["A"] <- list(NULL)
  }
  if (is.null(items$I)) { warning("Phenelope approved no I concepts, skipping ", ph); next }
  allItems[[ph]] <- do.call(rbind, items)
  sets <- lapply(setNames(names(items), names(items)), function(b)
    toCaprConceptSet(mergeBucket(items[[b]]), paste0(ph, " - ", setLabels[[b]])))
  tpl <- suppressMessages(suppressWarnings(buildXSpecCohort(
    sets$I, cs_T = sets$T, cs_A = sets$A, phenotypeLabel = tolower(ph), diseaseCourse = course)))
  base <- paste0(gsub("[^A-Za-z0-9]+", "_", tolower(ph)), "_xspec_", c(A = "acute", C = "chronic")[[course]])
  writeLines(Capr::as.json(tpl), file.path(outputFolder, paste0(base, ".json")))
  prev <- suppressMessages(buildPrevalenceCohort(sets$I, phenotypeLabel = tolower(ph), diseaseCourse = course))
  prevBase <- sub("_xspec_", "_prevalence_", base)
  writeLines(Capr::as.json(prev), file.path(outputFolder, paste0(prevBase, ".json")))
  summaryLines <- c(summaryLines, sprintf("## %s (%s, %s)", ph, base, prevBase),
    sprintf("- %s: %d concepts", names(items), vapply(items, function(x) if (is.null(x)) 0L else nrow(x), 0L)), "")
  message("built ", base, " and ", prevBase)
  builtFiles <- c(builtFiles, file.path(outputFolder, paste0(c(base, prevBase), ".json")))
}
write.csv(do.call(rbind, allItems), file.path(outputFolder, "concepts.csv"), row.names = FALSE)
writeLines(summaryLines, file.path(outputFolder, "summary.md"))

if (deployToAtlas) {
  if (!nzchar(atlasBaseUrl)) stop("Set the baseUrl environment variable or atlasBaseUrl")
  authorizeAtlas()
  deployed <- list()
  for (f in builtFiles) {
    name <- paste0(atlasNamePrefix, tools::file_path_sans_ext(basename(f)), atlasNameSuffix)
    deployed[[name]] <- data.frame(atlas_id = deployCohortToAtlas(f, name, atlasBaseUrl), name = name, file = basename(f))
  }
  write.csv(do.call(rbind, deployed), file.path(outputFolder, "atlas_cohorts.csv"), row.names = FALSE)
}
