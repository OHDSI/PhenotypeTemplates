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

test_that("invalid diseaseCourse errors", {
  expect_error(buildPrevalenceCohort(csI, "Test", "X"), "diseaseCourse")
})

csT <- mockCs(c(104L), "T")
csA <- mockCs(c(100L, 106L), "A")

xSpecJson <- function(...) {
  jsonlite::fromJSON(Capr::as.json(suppressMessages(buildXSpecCohort(...))), simplifyVector = FALSE)
}

test_that("xSpec acute and chronic differ in follow-up and repeat-diagnosis window", {
  acute <- xSpecJson(csI, csT, csA, "Test", "A")
  chronic <- xSpecJson(csI, csT, csA, "Test", "C")
  expect_equal(acute$PrimaryCriteria$ObservationWindow$PostDays, 30)
  expect_equal(chronic$PrimaryCriteria$ObservationWindow$PostDays, 365)
  expect_equal(acute$PrimaryCriteria$PrimaryCriteriaLimit$Type, "All")
  expect_equal(acute$ExpressionLimit$Type, "All")

  acuteRepeat <- acute$InclusionRules[[1]]$expression$Groups[[1]]$CriteriaList
  chronicRepeat <- chronic$InclusionRules[[1]]$expression$Groups[[1]]$CriteriaList
  expect_true(acuteRepeat[[1]]$Criteria$ConditionOccurrence$First)
  expect_equal(acuteRepeat[[2]]$Occurrence$Count, 2)
  expect_null(acuteRepeat[[2]]$Occurrence$IsDistinct)
  expect_equal(acuteRepeat[[2]]$StartWindow$Start$Days, 0)
  expect_true(chronicRepeat[[2]]$Occurrence$IsDistinct)
  expect_equal(chronicRepeat[[2]]$Occurrence$CountColumn, "START_DATE")
  expect_equal(
    vapply(acute$PrimaryCriteria$CriteriaList, function(c) names(c), ""),
    c("ConditionOccurrence", "Observation")
  )
  expect_equal(chronicRepeat[[2]]$StartWindow$Start$Days, 14)
})

test_that("xSpec has treatment branch in 3 domains and alternative-Dx exclusion", {
  json <- xSpecJson(csI, csT, csA, "Test", "A")
  rules <- json$InclusionRules
  expect_equal(vapply(rules, `[[`, "", "name"), c("Inclusion criteria", "Exclusion criteria"))
  expect_equal(
    vapply(rules[[1]]$expression$CriteriaList, function(c) names(c$Criteria), ""),
    c("DrugExposure", "ProcedureOccurrence", "DeviceExposure")
  )
  exclusion <- rules[[2]]$expression$CriteriaList[[1]]
  expect_equal(exclusion$Occurrence$Count, 0)
  expect_null(exclusion$StartWindow$Start$Days)
  expect_equal(exclusion$StartWindow$End$Days, 14)
})

test_that("xSpec with T and D requires both, with D from 14 days before index", {
  csD <- mockCs(110L, "D")
  rule <- xSpecJson(csI, csT, csA, "Test", "A", cs_D = csD, includeDiagnostic = TRUE)$InclusionRules[[1]]$expression
  expect_equal(rule$Type, "ANY")
  both <- rule$Groups[[1]]
  expect_equal(both$Type, "ALL")
  domains <- lapply(both$Groups, function(g) vapply(g$CriteriaList, function(c) names(c$Criteria), ""))
  expect_equal(domains[[1]], c("DrugExposure", "ProcedureOccurrence", "DeviceExposure"))
  expect_equal(domains[[2]], c("Observation", "ProcedureOccurrence", "Measurement"))
  dWindow <- both$Groups[[2]]$CriteriaList[[1]]$StartWindow
  expect_equal(dWindow$Start$Days, 14)
  expect_equal(dWindow$End$Days, 0)
  expect_equal(both$Groups[[2]]$CriteriaList[[1]]$Occurrence$Count, 1)
  expect_true(rule$Groups[[2]]$CriteriaList[[1]]$Criteria$ConditionOccurrence$First)
})

test_that("xSpec with only D uses D alone, and D is ignored by default", {
  csD <- mockCs(110L, "D")
  dOnly <- xSpecJson(csI, cs_A = csA, phenotypeLabel = "Test", diseaseCourse = "A", cs_D = csD,
                     includeDiagnostic = TRUE)
  expect_equal(
    vapply(dOnly$InclusionRules[[1]]$expression$CriteriaList, function(c) names(c$Criteria), ""),
    c("Observation", "ProcedureOccurrence", "Measurement")
  )
  off <- xSpecJson(csI, csT, csA, "Test", "A", cs_D = csD)
  expect_equal(off$InclusionRules, xSpecJson(csI, csT, csA, "Test", "A")$InclusionRules)
  expect_false("D" %in% vapply(off$ConceptSets, `[[`, "", "name"))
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
