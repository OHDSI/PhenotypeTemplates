# Builds PheValuator cohorts WITHOUT Pegasus concept sets: every concept set (I, T, A) is created from scratch
# by Phenelope (https://github.com/OHDSI/Phenelope) from the condition name and definition in
# ClinicalDefinitionMetadata.csv. There is no separate LLM review step; Phenelope's own adjudication decides.

# Configuration (paths are relative to the project root) ---------------------------------------------------------------
phenotypes <- c("Aortic stenosis", "Hypothyroidism", "Acute kidney injury", "acute myocardial infarction")
metadataFile <- "../phenotype_templating/extras/ClinicalDefinitionMetadata.csv"
outputFolder <- "output/xspec_scratch_gemini"
includeT <- TRUE
includeA <- TRUE

deployToAtlas <- TRUE
atlasBaseUrl <- Sys.getenv("baseUrl")
atlasAuthMethod <- "windows"
atlasNamePrefix <- "[PheValuator] "
atlasNameSuffix <- " [Auto-from-scratch]"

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

# The clinical definitions sent to Phenelope for each bucket
bucketDefinition <- function(bucket, condition, definition) {
  switch(bucket,
    I = paste0(condition, ": ", definition),
    T = paste0("Condition of interest: ", condition, "\n",
               "Treatment of condition of interest or treatment of complications of condition of interest which occur not later than a month after the condition of interest. ",
               "This treatment is very specific to a condition of interest - no other disorders require such a treatment, or complications of any other disorders can't have this treatment"),
    A = paste0("Condition of interest: ", condition, "\n",
               "Excluding diagnoses - if such diagnosis is present it makes the condition of interest impossible or very rare"))
}

phenelopeItems <- function(ph, bucket, name, definition, cacheFolder) {
  key <- gsub("[^A-Za-z0-9]+", "_", ph)
  f <- file.path(cacheFolder, sprintf("phenelope_%s_%s.rds", key, bucket))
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
                                    cacheFolder = file.path(cacheFolder, "phenelope_work", paste0(key, "_", bucket))),
        error = function(e) { message("Phenelope attempt ", attempt, " failed: ", substr(conditionMessage(e), 1, 120)); NULL })
      if (!is.null(expr)) break
    }
    if (is.null(expr)) stop("Phenelope failed for ", ph, " (", bucket, ")")
    saveRDS(expr, f)
  }
  it <- jsonlite::fromJSON(expr, simplifyVector = FALSE)$items
  if (!length(it)) return(NULL)
  chr <- function(v) if (is.null(v)) "" else as.character(v)
  data.frame(
    phenotype = ph, bucket = bucket,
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
    phenelopeItems(ph, b, paste0(m$condition_name, " - ", setLabels[[b]]),
                   bucketDefinition(b, m$condition_name, m$source_definition), cacheFolder)
  })
  if (is.null(items$I)) { warning("Phenelope approved no I concepts, skipping ", ph); next }
  allItems[[ph]] <- do.call(rbind, items)
  sets <- lapply(items, function(x) toCaprConceptSet(x, paste0(ph, " - ", setLabels[[x$bucket[1]]])))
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
