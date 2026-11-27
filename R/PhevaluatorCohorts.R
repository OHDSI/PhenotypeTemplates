#' @noRd
diseaseCourseLabel <- function(diseaseCourse) {
  if (length(diseaseCourse) != 1L || !diseaseCourse %in% c("A", "C")) {
    stop("diseaseCourse must be 'A' (acute) or 'C' (chronic)", call. = FALSE)
  }
  c(A = "acute", C = "chronic")[[diseaseCourse]]
}

#' Build a Phevaluator prevalence cohort
#'
#' Wraps the `Base` template of `outcomePhenotypeTpl()`: index on the disease
#' of interest (I) with no supporting evidence, hospitalization or exclusion
#' rules. The index is each person's earliest event, all qualifying events are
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

  cohortObj <- outcomePhenotypeTpl(
    cs_I = cs_I,
    phenotypeLabel = phenotypeLabel,
    templateSuffix = sprintf("Prevalence (%s)", courseLabel),
    primaryCriteriaLimit = "First",
    expressionLimit = "All",
    eraDays = 0L
  )
  attr(cohortObj, "cohortDescription") <- sprintf(
    "%s prevalence cohort (%s). Indexes on the earliest diagnosis of the disease of interest (I) per person; no supporting evidence, hospitalization or exclusion rules.",
    phenotypeLabel, courseLabel
  )
  cohortObj
}

#' Build a Phevaluator xSpec cohort
#'
#' Extremely specific (xSpec) cohort for PheValuator. Indexes on every
#' condition occurrence or observation of the disease of interest (I) with
#' enough follow-up
#' (30 days for acute, 365 days for chronic diseases), then requires:
#'
#' 1. Inclusion: a treatment (T: drug exposure, procedure or device) on the
#'    index date, OR the person's first-ever I diagnosis plus at least 2 I
#'    diagnoses in the window (index date only for acute; 14 days before to
#'    index for chronic, counting occurrences on distinct start dates).
#'    The repeat-diagnosis rules count condition occurrences only.
#' 2. Exclusion: no condition occurrence of an alternative diagnosis (A) any
#'    time before up to 14 days after index.
#'
#' All qualifying events are kept, the cohort exits at the end of the
#' observation period, and eras are collapsed with a gap of 0 days. Concepts
#' of I are removed from A first (see `resolveConceptSetOverlaps()`), so the
#' index diagnosis cannot exclude itself.
#'
#' @param cs_I ConceptSet for the disease of interest. Required.
#' @param cs_T ConceptSet for treatments, or NULL. If NULL, inclusion rule 1
#'   only uses the repeat-diagnosis branch.
#' @param cs_A ConceptSet for alternative diagnoses, or NULL. If NULL, the
#'   exclusion rule is omitted.
#' @param phenotypeLabel Character. Used in the cohort name.
#' @param diseaseCourse `"A"` (acute) or `"C"` (chronic).
#' @param requireTreatment If TRUE, stop when `cs_T` is NULL instead of
#'   dropping the treatment branch. Default FALSE.
#' @param requireAlternativeDx If TRUE, stop when `cs_A` is NULL (or empty
#'   after removing I concepts) instead of omitting the exclusion rule.
#'   Default FALSE.
#' @return A Capr Cohort object with `cohortName` and `cohortDescription`
#'   attributes.
#' @export
buildXSpecCohort <- function(cs_I,
                             cs_T = NULL,
                             cs_A = NULL,
                             phenotypeLabel,
                             diseaseCourse = c("A", "C"),
                             requireTreatment = FALSE,
                             requireAlternativeDx = FALSE) {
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

  repeatWindow <- if (isAcute) eventStarts(0, 0) else eventStarts(-14, 0)
  repeatDxBranch <- withAll(
    atLeast(1L, conditionOccurrence(cs_I, firstOccurrence()),
            duringInterval(repeatWindow)),
    atLeast(2L, conditionOccurrence(cs_I),
            duringInterval(repeatWindow),
            distinct = if (isAcute) NA else TRUE,
            countColumn = if (isAcute) NA_character_ else "START_DATE")
  )

  inclusionRule <- if (is.null(cs_T)) {
    repeatDxBranch
  } else {
    treatmentWindow <- duringInterval(eventStarts(0, 0))
    withAny(
      atLeast(1L, drugExposure(cs_T), treatmentWindow),
      atLeast(1L, procedure(cs_T), treatmentWindow),
      atLeast(1L, deviceExposure(cs_T), treatmentWindow),
      repeatDxBranch
    )
  }

  ruleList <- list(`Inclusion criteria` = inclusionRule)
  if (!is.null(cs_A)) {
    ruleList[["Exclusion criteria"]] <- withAll(
      exactly(0L, conditionOccurrence(cs_A),
              duringInterval(eventStarts(-Inf, 14)))
    )
  }

  cohortObj <- cohort(
    entry = entry(
      conditionOccurrence(cs_I),
      observation(cs_I),
      observationWindow = continuousObservation(0L, if (isAcute) 30L else 365L),
      primaryCriteriaLimit = "All",
      qualifiedLimit = "All"
    ),
    attrition = do.call(attrition, c(ruleList, list(expressionLimit = "All"))),
    exit = exit(endStrategy = observationExit()),
    era = era(eraDays = 0L)
  )

  attr(cohortObj, "cohortName") <- sprintf("[PheTpl] %s - xSpec (%s)", phenotypeLabel, courseLabel)
  attr(cohortObj, "cohortDescription") <- sprintf(
    "%s xSpec cohort (%s). Indexes on all diagnoses of the disease of interest (I) with %d days of follow-up; requires %s%s.",
    phenotypeLabel, courseLabel, if (isAcute) 30L else 365L,
    if (is.null(cs_T)) "a first-ever diagnosis with repeat diagnoses"
    else "treatment (T) on the index date or a first-ever diagnosis with repeat diagnoses",
    if (is.null(cs_A)) "" else "; excludes alternative diagnoses (A) up to 14 days after index"
  )
  cohortObj
}
