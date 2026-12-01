# Pegasus concept sets -> reviewed (filtered) concept sets -> xSpec cohorts
#
# Stages
#   1. Extract: pull the concept sets of each phenotype from the Pegasus database
#      (pertains = 'Disease of interest') and bucket them into I / D / T / A. D is skipped unless
#      includeDiagnostic = TRUE.
#   2. Review: keep only items rated "Specific and good", "Specific enough" or "Good exclusion".
#        reviewMode = "llm":  rate every item with an LLM (prompts in ./prompts, edit them freely)
#        reviewMode = "file": reuse item ratings from a previous review CSV (columns item_rating, item_reason)
#        reviewMode = "none": keep everything
#   3. Build: merge the kept items into one concept set per bucket and build the xSpec cohorts, plus a
#      prevalence cohort from the same reviewed I set.
#
# Environment variables for the Pegasus Postgres database: PEGASUS_DBMS, PEGASUS_CONNECTION_STRING,
# PEGASUS_DB_RO_USER, PEGASUS_DB_RO_PASSWORD, DATABASECONNECTOR_JAR_FOLDER.

# Configuration (paths are relative to the project root) ---------------------------------------------------------------
phenotypes <- c("Acute kidney injury", "Aortic stenosis", "anaphylaxis")
# Output of Pegasus generatePhenotypeMetaData(); lives outside this repository
metadataFile <- "../phenotype_templating/extras/ClinicalDefinitionMetadata.csv"
outputFolder <- "output/xspec_from_pegasus_o3"
promptFolder <- "extras/XSpecFromPegasus/prompts"

reviewMode <- "llm"
reviewFile <- "output/xspec_d_test/concept_set_items_reviewed_v3.csv"

# Diagnostic (D) evidence is off by default: test codes without result values are not specific
includeDiagnostic <- FALSE

# Only needed for reviewMode = "llm"
llmClient <- ellmer::chat_azure_openai(
  endpoint = gsub("/openai/deployments.*", "", keyring::key_get("genai_o3_endpoint")),
  api_version = "2024-12-01-preview",
  model = "o3",
  credentials = function() keyring::key_get("genai_api_gpt4_key")
)
maxItemsPerLlmCall <- Inf # one call per concept set, so the model sees descendants and exclusions together

# Functions ------------------------------------------------------------------------------------------------------------
categoryToBucket <- c("Disease of interest" = "I", "Diagnostic procedure" = "D", "Measurement" = "D",
                      "Drug" = "T", "Treatment procedure" = "T", "Alternative diagnosis" = "A")
keepRatings <- c("Specific and good", "Specific enough", "Good exclusion")

isKept <- function(rating) {
  startsWith(rating, "Specific and good") | startsWith(rating, "Specific enough") | startsWith(rating, "Good exclusion")
}

extractPegasusItems <- function(phenotypes) {
  cd <- DatabaseConnector::createConnectionDetails(
    dbms = Sys.getenv("PEGASUS_DBMS"),
    connectionString = Sys.getenv("PEGASUS_CONNECTION_STRING"),
    user = Sys.getenv("PEGASUS_DB_RO_USER"),
    password = Sys.getenv("PEGASUS_DB_RO_PASSWORD"),
    pathToDriver = Sys.getenv("DATABASECONNECTOR_JAR_FOLDER"))
  con <- DatabaseConnector::connect(cd)
  on.exit(DatabaseConnector::disconnect(con))
  sql <- sprintf("select p.phenotype_name, ptc.category, cs.concept_set_id, cs.concept_set_name,
      cs.circe_concept_set_expression as expr
    from pegasus.phenotype p
    join pegasus.phenotype_to_concept_set ptc on ptc.phenotype_id = p.phenotype_id
    join pegasus.concept_set cs on cs.concept_set_id = ptc.concept_set_id
    where p.phenotype_name in ('%s') and ptc.pertains = 'Disease of interest'
      and ptc.category in ('%s') and cs.valid = 1",
    paste(phenotypes, collapse = "','"), paste(names(categoryToBucket), collapse = "','"))
  x <- DatabaseConnector::querySql(con, sql)
  names(x) <- tolower(names(x))
  chr <- function(v) if (is.null(v)) "" else as.character(v)
  rows <- lapply(seq_len(nrow(x)), function(i) {
    if (is.na(x$expr[i]) || !nzchar(x$expr[i])) return(NULL)
    it <- jsonlite::fromJSON(x$expr[i], simplifyVector = FALSE)$items
    if (!length(it)) return(NULL)
    data.frame(
      phenotype = x$phenotype_name[i], bucket = unname(categoryToBucket[x$category[i]]),
      concept_set_id = x$concept_set_id[i], concept_set_name = x$concept_set_name[i],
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
  })
  items <- do.call(rbind, rows)
  items <- items[!duplicated(items[c("phenotype", "bucket", "concept_set_id", "concept_id", "is_excluded")]), ]
  items[order(items$phenotype, items$bucket, items$concept_set_name, items$is_excluded, items$concept_name), ]
}

loadPrompts <- function(promptFolder) {
  rd <- function(f) paste(readLines(file.path(promptFolder, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  list(system = rd("system.txt"), user = rd("user.txt"),
       roles = vapply(c("I", "T", "D", "A"), function(b) rd(paste0("role_", b, ".txt")), ""))
}

fillTemplate <- function(template, values) {
  for (nm in names(values)) template <- gsub(paste0("{", nm, "}"), values[[nm]], template, fixed = TRUE)
  template
}

reviewItemsWithLlm <- function(items, meta, llmClient, prompts, cacheFolder, maxItems = 150) {
  outputType <- ellmer::type_object(
    items = ellmer::type_array(ellmer::type_object(
      concept_id = ellmer::type_number(),
      rating = ellmer::type_enum(c("Specific and good", "Specific enough", "Weak",
                                   "Good exclusion", "Questionable exclusion")),
      keep = ellmer::type_boolean(),
      reason = ellmer::type_string())))
  dir.create(cacheFolder, showWarnings = FALSE, recursive = TRUE)
  key <- unique(items[c("phenotype", "bucket", "concept_set_id", "concept_set_name")])
  results <- list()
  for (k in seq_len(nrow(key))) {
    s <- items[items$phenotype == key$phenotype[k] & items$bucket == key$bucket[k] &
                 items$concept_set_id == key$concept_set_id[k], ]
    m <- meta[tolower(meta$source_phenotype) == tolower(key$phenotype[k]), ][1, ]
    chunks <- split(seq_len(nrow(s)), ceiling(seq_len(nrow(s)) / maxItems))
    for (ci in seq_along(chunks)) {
      d <- s[chunks[[ci]], ]
      cacheFile <- file.path(cacheFolder, sprintf("%s_%s_%s_%d.rds", gsub("[^A-Za-z0-9]+", "_", key$phenotype[k]),
                                                  key$bucket[k], key$concept_set_id[k], ci))
      if (file.exists(cacheFile)) {
        res <- readRDS(cacheFile)
      } else {
        prompt <- fillTemplate(prompts$user, list(
          category = key$bucket[k], category_role = prompts$roles[[key$bucket[k]]],
          source_phenotype = m$source_phenotype, source_definition = m$source_definition,
          clinical_rationale = m$clinical_rationale, clinical_course = m$clinical_course,
          expected_care_setting = m$expected_care_setting,
          requires_diagnostic_test_or_procedure = m$requires_diagnostic_test_or_procedure,
          requires_active_treatment_within_30d = m$requires_active_treatment_within_30d,
          concept_set_name = key$concept_set_name[k],
          items_table = paste(sprintf("%.0f | %s | %s | %s | %s", d$concept_id, d$concept_name, d$domain_id,
                                      toupper(d$is_excluded), toupper(d$include_descendants)), collapse = "\n")))
        res <- NULL
        # Retry transient endpoint errors; the prompt is varied slightly so a retry isn't routed the same way.
        for (attempt in 1:15) {
          res <- tryCatch({
            llmClient$set_system_prompt(prompts$system)
            llmClient$set_turns(list())
            llmClient$chat_structured(if (attempt == 1) prompt else paste0(prompt, "\n(retry ", attempt, ")"),
                                      echo = "none", type = outputType)
          }, error = function(e) {
            message("LLM attempt ", attempt, " failed: ", substr(conditionMessage(e), 1, 120))
            NULL
          })
          if (!is.null(res)) break
          Sys.sleep(1)
        }
        if (is.null(res)) stop("LLM failed for concept set ", key$concept_set_name[k])
        saveRDS(res, cacheFile)
      }
      r <- as.data.frame(res$items, stringsAsFactors = FALSE)
      d$item_rating <- as.character(r$rating)[match(d$concept_id, r$concept_id)]
      d$item_reason <- as.character(r$reason)[match(d$concept_id, r$concept_id)]
      d$item_rating[is.na(d$item_rating)] <- "Weak"
      d$item_reason[is.na(d$item_reason)] <- "Not returned by the LLM"
      results[[length(results) + 1]] <- d
    }
    message(sprintf("reviewed %s | %s | %s", key$phenotype[k], key$bucket[k], key$concept_set_name[k]))
  }
  do.call(rbind, results)
}

reviewItemsFromFile <- function(items, reviewFile) {
  prev <- read.csv(reviewFile, stringsAsFactors = FALSE)
  idx <- match(paste(items$phenotype, items$concept_set_id, items$concept_id, items$is_excluded),
               paste(prev$phenotype, prev$concept_set_id, prev$concept_id, prev$is_excluded))
  items$item_rating <- prev$item_rating[idx]
  items$item_reason <- prev$item_reason[idx]
  if (anyNA(idx)) {
    message(sum(is.na(idx)), " items have no rating in the review file and are dropped")
    items$item_rating[is.na(idx)] <- "Unrated"
    items$item_reason[is.na(idx)] <- "Not in the review file"
  }
  items
}

# Merges the kept items of all sets in a bucket. An exclusion is only meaningful relative to the set that
# contains it, so exclusions are dropped when their set kept no included item or when another set includes
# the same concept.
mergeBucket <- function(kept) {
  hasInc <- tapply(!kept$is_excluded, kept$concept_set_id, any)
  kept <- kept[!kept$is_excluded | hasInc[as.character(kept$concept_set_id)], ]
  inc <- kept[!kept$is_excluded, ]
  exc <- kept[kept$is_excluded & !(kept$concept_id %in% inc$concept_id), ]
  inc$include_descendants <- ave(inc$include_descendants, inc$concept_id, FUN = any)
  inc$include_mapped <- ave(inc$include_mapped, inc$concept_id, FUN = any)
  merged <- rbind(inc[!duplicated(inc$concept_id), ], exc[!duplicated(exc$concept_id), ])
  merged
}

toCaprConceptSet <- function(merged, name) {
  if (is.null(merged) || nrow(merged) == 0) return(NULL)
  items <- lapply(seq_len(nrow(merged)), function(i) {
    r <- merged[i, ]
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
  writeLines(jsonlite::toJSON(list(items = items), auto_unbox = TRUE), path)
  Capr::readConceptSet(path, name = name)
}

# Run ------------------------------------------------------------------------------------------------------------------
pkgload::load_all(".", quiet = TRUE)
dir.create(outputFolder, recursive = TRUE, showWarnings = FALSE)
meta <- read.csv(metadataFile, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
# The metadata CSV contains UTF-8 text that was re-encoded as CP1252 (e.g. "Â²"); undo that where possible
repairMojibake <- function(x) {
  y <- iconv(x, "UTF-8", "CP1252")
  Encoding(y) <- "UTF-8"
  ifelse(is.na(y) | !validUTF8(y), x, y)
}
meta[] <- lapply(meta, function(col) if (is.character(col)) repairMojibake(col) else col)

items <- extractPegasusItems(phenotypes)
if (!includeDiagnostic) items <- items[items$bucket != "D", ]
write.csv(items, file.path(outputFolder, "01_pegasus_items.csv"), row.names = FALSE)
message("extracted ", nrow(items), " items")

reviewed <- switch(reviewMode,
  llm = {
    if (is.null(llmClient)) stop("Set llmClient for reviewMode = 'llm'")
    reviewItemsWithLlm(items, meta, llmClient, loadPrompts(promptFolder),
                       file.path(outputFolder, "llm_cache"), maxItemsPerLlmCall)
  },
  file = reviewItemsFromFile(items, reviewFile),
  none = transform(items, item_rating = "Specific enough", item_reason = "Not reviewed"))
reviewed$keep <- isKept(reviewed$item_rating)
write.csv(reviewed, file.path(outputFolder, "02_items_reviewed.csv"), row.names = FALSE)

summaryLines <- "# xSpec cohorts from Pegasus concept sets\n"
for (ph in phenotypes) {
  m <- meta[tolower(meta$source_phenotype) == tolower(ph), ][1, ]
  course <- if (grepl("^TRANSIENT", m$clinical_course)) "A" else "C"
  d <- reviewed[reviewed$phenotype == ph, ]
  sets <- lapply(c(I = "I", D = "D", T = "T", A = "A"), function(b) {
    merged <- mergeBucket(d[d$bucket == b & d$keep, ])
    toCaprConceptSet(merged, paste0(ph, " (", b, ")"))
  })
  tpl <- suppressMessages(suppressWarnings(buildXSpecCohort(
    sets$I, cs_T = sets$T, cs_A = sets$A, cs_D = sets$D,
    phenotypeLabel = tolower(ph), diseaseCourse = course, includeDiagnostic = includeDiagnostic)))
  base <- paste0(gsub("[^A-Za-z0-9]+", "_", tolower(ph)), "_xspec_", c(A = "acute", C = "chronic")[[course]])
  writeLines(Capr::as.json(tpl), file.path(outputFolder, paste0(base, ".json")))
  prev <- suppressMessages(buildPrevalenceCohort(sets$I, phenotypeLabel = tolower(ph), diseaseCourse = course))
  prevBase <- sub("_xspec_", "_prevalence_", base)
  writeLines(Capr::as.json(prev), file.path(outputFolder, paste0(prevBase, ".json")))
  tab <- table(d$bucket, d$keep)
  summaryLines <- c(summaryLines, sprintf("## %s (%s, %s)", ph, base, prevBase),
    sprintf("- %s: %d kept / %d dropped", rownames(tab), tab[, "TRUE"], tab[, "FALSE"]), "")
  message("built ", base, " and ", prevBase)
}
writeLines(summaryLines, file.path(outputFolder, "summary.md"))
