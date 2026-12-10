csI <- mockCs(c(100L), "I")

test_that("prevalence cohort has no attrition rules and is named by course", {
  acute <- buildPrevalenceCohort(csI, "Test", "A")
  chronic <- buildPrevalenceCohort(csI, "Test", "C")
  expect_length(names(acute@attrition@rules), 0)
  expect_equal(attr(acute, "cohortName"), "[PheTpl] Test - Prevalence (acute)")
  expect_equal(attr(chronic, "cohortName"), "[PheTpl] Test - Prevalence (chronic)")
})

test_that("prevalence cohort uses earliest index event and all qualifying events", {
  json <- jsonlite::fromJSON(Capr::as.json(buildPrevalenceCohort(csI, "Test", "A")),
                             simplifyVector = FALSE)
  expect_equal(json$PrimaryCriteria$PrimaryCriteriaLimit$Type, "First")
  expect_equal(json$ExpressionLimit$Type, "All")
  expect_equal(json$CollapseSettings$CollapseType, "ERA")
  expect_equal(json$CollapseSettings$EraPad, 0)
  expect_equal(json$PrimaryCriteria$ObservationWindow$PriorDays, 0)
  expect_equal(json$PrimaryCriteria$ObservationWindow$PostDays, 0)
})

test_that("prevalence cohort queries the domains of I", {
  csI2 <- csI
  csI2@Expression[[1]]@Concept@domain_id <- "Condition"
  json <- jsonlite::fromJSON(Capr::as.json(buildPrevalenceCohort(csI2, "Test", "A")), simplifyVector = FALSE)
  expect_equal(vapply(json$PrimaryCriteria$CriteriaList, function(c) names(c), ""), "ConditionOccurrence")
  default <- jsonlite::fromJSON(Capr::as.json(buildPrevalenceCohort(csI, "Test", "A")), simplifyVector = FALSE)
  expect_equal(vapply(default$PrimaryCriteria$CriteriaList, function(c) names(c), ""),
               c("ConditionOccurrence", "Observation"))
})

test_that("invalid diseaseCourse errors", {
  expect_error(buildPrevalenceCohort(csI, "Test", "X"), "diseaseCourse")
})

csT <- mockCs(c(104L), "T")
csA <- mockCs(c(100L, 106L), "A")

xSpecJson <- function(...) {
  jsonlite::fromJSON(Capr::as.json(suppressMessages(buildXSpecCohort(...))), simplifyVector = FALSE)
}

domainsOf <- function(group) vapply(group$CriteriaList, function(c) names(c$Criteria), "")

# Inclusion is ANY of: repeat-diagnosis branch (ALL of 2 groups) and treatment branch (ALL of I, T[, D])
repeatBranch <- function(json) json$InclusionRules[[1]]$expression$Groups[[1]]$Groups
treatmentBranch <- function(json) json$InclusionRules[[1]]$expression$Groups[[2]]$Groups

test_that("xSpec acute and chronic differ in follow-up and repeat-diagnosis window", {
  acute <- xSpecJson(csI, csT, csA, "Test", "A")
  chronic <- xSpecJson(csI, csT, csA, "Test", "C")
  expect_equal(acute$PrimaryCriteria$ObservationWindow$PostDays, 30)
  expect_equal(chronic$PrimaryCriteria$ObservationWindow$PostDays, 365)
  expect_equal(acute$PrimaryCriteria$PrimaryCriteriaLimit$Type, "All")
  expect_equal(acute$ExpressionLimit$Type, "All")
  expect_equal(
    vapply(acute$PrimaryCriteria$CriteriaList, function(c) names(c), ""),
    c("ConditionOccurrence", "Observation")
  )
  expect_equal(acute$InclusionRules[[1]]$expression$Type, "ANY")

  acuteRepeat <- repeatBranch(acute)
  chronicRepeat <- repeatBranch(chronic)
  expect_true(acuteRepeat[[1]]$CriteriaList[[1]]$Criteria$ConditionOccurrence$First)
  expect_equal(acuteRepeat[[2]]$CriteriaList[[1]]$Occurrence$Count, 2)
  expect_null(acuteRepeat[[2]]$CriteriaList[[1]]$Occurrence$IsDistinct)
  expect_equal(acuteRepeat[[2]]$CriteriaList[[1]]$StartWindow$Start$Days, 0)
  expect_equal(chronicRepeat[[1]]$CriteriaList[[1]]$StartWindow$Start$Days, 14)
  expect_true(chronicRepeat[[2]]$CriteriaList[[1]]$Occurrence$IsDistinct)
  expect_equal(chronicRepeat[[2]]$CriteriaList[[1]]$Occurrence$CountColumn, "START_DATE")
  expect_equal(chronicRepeat[[2]]$CriteriaList[[1]]$StartWindow$Start$Days, 14)
})

test_that("xSpec treatment branch needs first-ever I and T on the index date, plus an alternative-Dx exclusion", {
  json <- xSpecJson(csI, csT, csA, "Test", "C")
  rules <- json$InclusionRules
  expect_equal(vapply(rules, `[[`, "", "name"), c("Inclusion criteria", "Exclusion criteria"))
  groups <- treatmentBranch(json)
  expect_length(groups, 2)
  expect_equal(domainsOf(groups[[1]]), c("ConditionOccurrence", "Observation"))
  expect_true(groups[[1]]$CriteriaList[[1]]$Criteria$ConditionOccurrence$First)
  expect_equal(groups[[1]]$CriteriaList[[1]]$StartWindow$Start$Days, 14)
  expect_equal(groups[[1]]$CriteriaList[[1]]$StartWindow$End$Days, 0)
  acuteGroups <- treatmentBranch(xSpecJson(csI, csT, csA, "Test", "A"))
  expect_equal(acuteGroups[[1]]$CriteriaList[[1]]$StartWindow$Start$Days, 0)
  expect_equal(domainsOf(groups[[2]]), c("DrugExposure", "ProcedureOccurrence", "DeviceExposure"))
  expect_equal(groups[[2]]$CriteriaList[[1]]$StartWindow$Start$Days, 0)
  exclusion <- rules[[2]]$expression$CriteriaList[[1]]
  expect_equal(exclusion$Occurrence$Count, 0)
  expect_null(exclusion$StartWindow$Start$Days)
  expect_equal(exclusion$StartWindow$End$Days, 14)
})

test_that("xSpec queries the domains of the concepts in I and T", {
  csI2 <- csI
  csI2@Expression[[1]]@Concept@domain_id <- "Condition"
  csT2 <- csT
  csT2@Expression[[1]]@Concept@domain_id <- "Drug"
  json <- xSpecJson(csI2, csT2, csA, "Test", "A")
  expect_equal(vapply(json$PrimaryCriteria$CriteriaList, function(c) names(c), ""), "ConditionOccurrence")
  groups <- treatmentBranch(json)
  expect_equal(domainsOf(groups[[1]]), "ConditionOccurrence")
  expect_equal(domainsOf(groups[[2]]), "DrugExposure")

  csT3 <- mockCs(c(104L, 105L), "T")
  csT3@Expression[[1]]@Concept@domain_id <- "Drug"
  csT3@Expression[[2]]@Concept@domain_id <- "Procedure"
  groups <- treatmentBranch(xSpecJson(csI2, csT3, csA, "Test", "A"))
  expect_equal(domainsOf(groups[[2]]), c("DrugExposure", "ProcedureOccurrence"))
})

test_that("xSpec with T and D requires first-ever I, T and D, with D from 14 days before index", {
  csD <- mockCs(110L, "D")
  groups <- treatmentBranch(xSpecJson(csI, csT, csA, "Test", "A", cs_D = csD, includeDiagnostic = TRUE))
  expect_length(groups, 3)
  expect_equal(domainsOf(groups[[2]]), c("DrugExposure", "ProcedureOccurrence", "DeviceExposure"))
  expect_equal(domainsOf(groups[[3]]), c("Observation", "ProcedureOccurrence", "Measurement"))
  dWindow <- groups[[3]]$CriteriaList[[1]]$StartWindow
  expect_equal(dWindow$Start$Days, 14)
  expect_equal(dWindow$End$Days, 0)
  expect_true(groups[[1]]$CriteriaList[[1]]$Criteria$ConditionOccurrence$First)
})

test_that("xSpec with only D uses first-ever I and D, and D is ignored by default", {
  csD <- mockCs(110L, "D")
  dOnly <- xSpecJson(csI, cs_A = csA, phenotypeLabel = "Test", diseaseCourse = "A", cs_D = csD,
                     includeDiagnostic = TRUE)
  groups <- treatmentBranch(dOnly)
  expect_length(groups, 2)
  expect_equal(domainsOf(groups[[2]]), c("Observation", "ProcedureOccurrence", "Measurement"))
  off <- xSpecJson(csI, csT, csA, "Test", "A", cs_D = csD)
  expect_equal(off$InclusionRules, xSpecJson(csI, csT, csA, "Test", "A")$InclusionRules)
  expect_false("D" %in% vapply(off$ConceptSets, `[[`, "", "name"))
})

test_that("xSpec without T or D only has the repeat-diagnosis branch", {
  json <- xSpecJson(csI, cs_A = csA, phenotypeLabel = "Test", diseaseCourse = "A")
  expect_equal(json$InclusionRules[[1]]$expression$Type, "ALL")
  expect_equal(domainsOf(json$InclusionRules[[1]]$expression$Groups[[1]]), c("ConditionOccurrence", "Observation"))
})
test_that("xSpec exclusion queries the domains of A", {
  csA2 <- mockCs(106L, "A")
  csA2@Expression[[1]]@Concept@domain_id <- "Observation"
  exclusion <- xSpecJson(csI, csT, csA2, "Test", "A")$InclusionRules[[2]]$expression
  expect_equal(vapply(exclusion$CriteriaList, function(c) names(c$Criteria), ""), "Observation")
})

test_that("xSpec removes I concepts from A", {
  json <- xSpecJson(csI, csT, csA, "Test", "A")
  aSet <- Filter(function(s) s$name == "A", json$ConceptSets)[[1]]
  expect_equal(vapply(aSet$expression$items, function(i) i$concept$CONCEPT_ID, 1), 106)
})

test_that("xSpec drops missing T branch and A rule unless required", {
  tpl <- buildXSpecCohort(csI, phenotypeLabel = "Test", diseaseCourse = "C")
  expect_equal(names(tpl@attrition@rules), "Inclusion criteria")
  expect_equal(attr(tpl, "cohortName"), "[PheTpl] Test - xSpec (chronic)")
  expect_error(
    buildXSpecCohort(csI, phenotypeLabel = "Test", diseaseCourse = "A", requireTreatment = TRUE),
    "cs_T"
  )
  expect_error(
    suppressMessages(buildXSpecCohort(csI, cs_A = mockCs(100L, "A"), phenotypeLabel = "Test",
                                      diseaseCourse = "A", requireAlternativeDx = TRUE)),
    "cs_A"
  )
})
