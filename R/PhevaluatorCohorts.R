#' @noRd
diseaseCourseLabel <- function(diseaseCourse) {
  if (length(diseaseCourse) != 1L || !diseaseCourse %in% c("A", "C")) {
    stop("diseaseCourse must be 'A' (acute) or 'C' (chronic)", call. = FALSE)
  }
  c(A = "acute", C = "chronic")[[diseaseCourse]]
}

#' Build a Phevaluator prevalence cohort
#'
#' Wraps the entry of the disease of interest (I) with no supporting evidence,
#' hospitalization or exclusion rules. The domain tables queried follow the
#' domains of the I concepts (condition and observation when they carry no
#' known domain). The index is each person's earliest event, all qualifying events are
#' kept, the cohort exits at the end of the observation period, and eras are
#' collapsed with a gap of 0 days. The template is currently the same for
#' acute and chronic diseases; `diseaseCourse` only labels the cohort.
#'
#' @param cs_I ConceptSet for the disease of interest. Required.
#' @param phenotypeLabel Character. Used in the cohort name.
#' @param diseaseCourse `"A"` (acute) or `"C"` (chronic).
#' @return A Capr Cohort object with `cohortName` and `cohortDescription`
#'   attributes.
#' @export
buildPrevalenceCohort <- function(cs_I,
                                  phenotypeLabel,
                                  diseaseCourse = c("A", "C")) {
  courseLabel <- diseaseCourseLabel(diseaseCourse)
  if (is.null(cs_I)) stop("cs_I (disease of interest) is required", call. = FALSE)
  if (missing(phenotypeLabel) || !nzchar(phenotypeLabel)) {
    stop("phenotypeLabel is required", call. = FALSE)
  }

  domainsI <- conceptSetDomains(cs_I, c("Condition", "Observation"))
  cohortObj <- cohort(
    entry = do.call(entry, c(
      lapply(domainsI, function(d) domainBuilders[[d]](cs_I)),
      list(primaryCriteriaLimit = "First")
    )),
    attrition = attrition(expressionLimit = "All"),
    exit = exit(endStrategy = observationExit()),
    era = era(eraDays = 0L)
  )
  attr(cohortObj, "cohortName") <- sprintf("[PheTpl] %s - Prevalence (%s)", phenotypeLabel, courseLabel)
  attr(cohortObj, "cohortDescription") <- sprintf(
    "%s prevalence cohort (%s). Indexes on the earliest diagnosis of the disease of interest (I) per person; no supporting evidence, hospitalization or exclusion rules.",
    phenotypeLabel, courseLabel
  )
  cohortObj
}

#' @noRd
domainBuilders <- list(
  Condition = conditionOccurrence,
  Observation = observation,
  Drug = drugExposure,
  Procedure = procedure,
  Device = deviceExposure,
  Measurement = measurement
)

# Domains of the non-excluded concepts of a concept set; `default` is used
# when the concepts carry no known domain.
#' @noRd
conceptSetDomains <- function(cs, default) {
  domains <- vapply(cs@Expression, function(x) {
    if (x@isExcluded) "" else x@Concept@domain_id
  }, character(1))
  found <- intersect(names(domainBuilders), domains)
  if (length(found) == 0L) default else found
}

# One criterion per domain, to be combined with withAny().
#' @noRd
domainCriteria <- function(cs, domains, window, ..., count = 1L, queryArgs = list()) {
  lapply(domains, function(d) {
    query <- do.call(domainBuilders[[d]], c(list(cs), queryArgs))
    atLeast(count, query, duringInterval(window), ...)
  })
}

#' Build a Phevaluator xSpec cohort
#'
#' Extremely specific (xSpec) cohort for PheValuator. Indexes on every
#' occurrence of the disease of interest (I) with enough follow-up
#' (30 days for acute, 365 days for chronic diseases). The domain tables used
#' for I, T and D follow the domains of their concepts (for example condition
#' and observation for I), and every domain found is queried wherever the
#' concept set is used. Concepts without a known domain use the defaults:
#' condition and observation for I, drug, procedure and device for T,
#' observation, procedure and measurement for D. It then requires:
#'
#' 1. Inclusion, any of:
#'    - Repeat diagnoses, ALL of: the person's first-ever I occurrence in the
#'      window, and at least 2 I occurrences in the window (index date only
#'      for acute; 14 days before to index for chronic, counting occurrences
#'      on distinct start dates).
#'    - Treatment evidence, ALL of: the person's first-ever I occurrence in the
#'      window (index date only for acute; 14 days before to index for
#'      chronic), any T occurrence (in any T domain) on the index date,
#'      and, when D is used, a diagnostic procedure or test (D) from 14 days
#'      before up to the index date. Omitted when there is neither T nor D.
#' 2. Exclusion: no occurrence of an alternative diagnosis (A, in the domains of
#'    its concepts, condition by default) any time before up to 14 days after index.
#'
#' All qualifying events are kept, the cohort exits at the end of the
#' observation period, and eras are collapsed with a gap of 0 days. Concepts
#' of I are removed from A first (see `resolveConceptSetOverlaps()`), so the
#' index diagnosis cannot exclude itself.
#'
#' @param cs_I ConceptSet for the disease of interest. Required.
#' @param cs_T ConceptSet for treatments, or NULL. If NULL and D is not
#'   used, inclusion rule 1 only uses the repeat-diagnosis branch.
#' @param cs_A ConceptSet for alternative diagnoses, or NULL. If NULL, the
#'   exclusion rule is omitted.
#' @param phenotypeLabel Character. Used in the cohort name.
#' @param diseaseCourse `"A"` (acute) or `"C"` (chronic).
#' @param requireTreatment If TRUE, stop when `cs_T` is NULL instead of
#'   dropping the treatment branch. Default FALSE.
#' @param requireAlternativeDx If TRUE, stop when `cs_A` is NULL (or empty
#'   after removing I concepts) instead of omitting the exclusion rule.
#'   Default FALSE.
#' @param cs_D ConceptSet for diagnostic procedures and measurements, or
#'   NULL. Ignored unless `includeDiagnostic = TRUE`.
#' @param includeDiagnostic If TRUE and `cs_D` is supplied, D is used in the
#'   treatment evidence as described above. Default FALSE, because a test
#'   code without its result value says little about the diagnosis.
#' @return A Capr Cohort object with `cohortName` and `cohortDescription`
#'   attributes.
#' @export
buildXSpecCohort <- function(cs_I,
                             cs_T = NULL,
                             cs_A = NULL,
                             phenotypeLabel,
                             diseaseCourse = c("A", "C"),
                             requireTreatment = FALSE,
                             requireAlternativeDx = FALSE,
                             cs_D = NULL,
                             includeDiagnostic = FALSE) {
  if (is.null(cs_I)) stop("cs_I (disease of interest) is required", call. = FALSE)
  if (missing(phenotypeLabel) || !nzchar(phenotypeLabel)) {
    stop("phenotypeLabel is required", call. = FALSE)
  }
  courseLabel <- diseaseCourseLabel(diseaseCourse)
  isAcute <- diseaseCourse == "A"

  if (is.null(cs_T) && isTRUE(requireTreatment)) {
    stop("cs_T (treatment) is required when requireTreatment = TRUE", call. = FALSE)
  }
  if (!is.null(cs_A)) {
    cs_A <- resolveConceptSetOverlaps(cs_I, cs_A = cs_A)$cs_A
  }
  if (is.null(cs_A) && isTRUE(requireAlternativeDx)) {
    stop("cs_A (alternative diagnoses) is required when requireAlternativeDx = TRUE", call. = FALSE)
  }

  domainsI <- conceptSetDomains(cs_I, c("Condition", "Observation"))
  useD <- !is.null(cs_D) && isTRUE(includeDiagnostic)

  firstIDx <- function(window) {
    do.call(withAny, domainCriteria(cs_I, domainsI, window, queryArgs = list(firstOccurrence())))
  }
  treatmentCriteria <- if (is.null(cs_T)) list() else {
    domainCriteria(cs_T, conceptSetDomains(cs_T, c("Drug", "Procedure", "Device")), eventStarts(0, 0))
  }
  diagnosticCriteria <- if (!useD) list() else {
    domainCriteria(cs_D, conceptSetDomains(cs_D, c("Observation", "Procedure", "Measurement")),
                   eventStarts(-14, 0))
  }

  repeatWindow <- if (isAcute) eventStarts(0, 0) else eventStarts(-14, 0)
  repeatDxBranch <- withAll(
    firstIDx(repeatWindow),
    do.call(withAny, domainCriteria(
      cs_I, domainsI, repeatWindow, count = 2L,
      distinct = if (isAcute) NA else TRUE,
      countColumn = if (isAcute) NA_character_ else "START_DATE"
    ))
  )

  inclusionRule <- if (length(treatmentCriteria) > 0L || length(diagnosticCriteria) > 0L) {
    parts <- list(firstIDx(repeatWindow))
    if (length(treatmentCriteria) > 0L) parts <- c(parts, list(do.call(withAny, treatmentCriteria)))
    if (length(diagnosticCriteria) > 0L) parts <- c(parts, list(do.call(withAny, diagnosticCriteria)))
    withAny(repeatDxBranch, do.call(withAll, parts))
  } else {
    repeatDxBranch
  }

  ruleList <- list(`Inclusion criteria` = inclusionRule)
  if (!is.null(cs_A)) {
    ruleList[["Exclusion criteria"]] <- do.call(withAll, lapply(
      conceptSetDomains(cs_A, "Condition"),
      function(d) exactly(0L, domainBuilders[[d]](cs_A), duringInterval(eventStarts(-Inf, 14)))
    ))
  }

  cohortObj <- cohort(
    entry = do.call(entry, c(
      lapply(domainsI, function(d) domainBuilders[[d]](cs_I)),
      list(observationWindow = continuousObservation(0L, if (isAcute) 30L else 365L),
           primaryCriteriaLimit = "All",
           qualifiedLimit = "All")
    )),
    attrition = do.call(attrition, c(ruleList, list(expressionLimit = "All"))),
    exit = exit(endStrategy = observationExit()),
    era = era(eraDays = 0L)
  )

  attr(cohortObj, "cohortName") <- sprintf("[PheTpl] %s - xSpec (%s)", phenotypeLabel, courseLabel)
  attr(cohortObj, "cohortDescription") <- sprintf(
    "%s xSpec cohort (%s). Indexes on all occurrences of the disease of interest (I) with %d days of follow-up; requires %s%s.",
    phenotypeLabel, courseLabel, if (isAcute) 30L else 365L,
    if (length(treatmentCriteria) > 0L && length(diagnosticCriteria) > 0L)
      "a first-ever diagnosis with repeat diagnoses, or the first-ever diagnosis together with treatment (T) on the index date and a diagnostic procedure or measurement (D) from 14 days before index"
    else if (length(treatmentCriteria) > 0L)
      "a first-ever diagnosis with repeat diagnoses, or the first-ever diagnosis together with treatment (T) on the index date"
    else if (length(diagnosticCriteria) > 0L)
      "a first-ever diagnosis with repeat diagnoses, or the first-ever diagnosis together with a diagnostic procedure or measurement (D) from 14 days before index"
    else "a first-ever diagnosis with repeat diagnoses",
    if (is.null(cs_A)) "" else "; excludes alternative diagnoses (A) up to 14 days after index"
  )
  cohortObj
}
