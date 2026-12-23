
# No Parameter Endpoints -------------------------------------------------------
test_that("test endpoints- no parameters works without error", {
  skip_on_cran()
  skip_if(httr::http_error("www.cbioportal.org/api"))

  db_test <- "public"
  set_cbioportal_db(db = db_test)

  endpoint_funs <- c(available_profiles = available_profiles,
                     available_gene_panels = available_gene_panels,
                     available_studies = available_studies,
                     get_genes = get_genes)

  res <- expect_error(purrr::map(endpoint_funs,
                                 function(fn) rlang::exec(fn)), NA)

  expect_equal(names(res), names(endpoint_funs))

})

test_that("available_studies returns one row per study including empty resourceCounts", {
  skip_if_not(exists("local_mocked_bindings", envir = asNamespace("testthat")))

  mock_studies <- list(
    list(
      studyId = "acc_tcga",
      name = "Adrenocortical Carcinoma",
      resourceCounts = list()
    ),
    list(
      studyId = "msk_spectrum_tme_2022",
      name = "Ovarian Cancer - MSK SPECTRUM",
      pmid = "36517593",
      resourceCounts = list(
        list(resourceId = "CHROMOSCOPE", sampleCount = 39L),
        list(resourceId = "HE", sampleCount = 37L)
      )
    )
  )

  testthat::local_mocked_bindings(
    cbp_api = function(...) list(content = mock_studies),
    .package = "cbioportalR"
  )

  res <- available_studies(base_url = "public")
  expect_equal(nrow(res), 2L)
  expect_equal(res$studyId, c("acc_tcga", "msk_spectrum_tme_2022"))
  expect_equal(names(res)[1], "studyId")
  expect_equal(res$pmid, c(NA_character_, "36517593"))

  testthat::local_mocked_bindings(
    cbp_api = function(...) list(content = list()),
    .package = "cbioportalR"
  )

  empty_res <- available_studies(base_url = "public")
  expect_equal(nrow(empty_res), 0L)
})

test_that("available_studies retrieves all public studies without duplicates", {
  skip_on_cran()
  skip_if(httr::http_error("www.cbioportal.org/api"))

  set_cbioportal_db(db = "public")
  res <- available_studies()

  expect_gt(nrow(res), 400L)
  expect_equal(nrow(res), length(unique(res$studyId)))
  expect_equal(names(res)[1], "studyId")
  expect_true(all(c("acc_tcga", "blca_nmibc_2017", "msk_spectrum_tme_2022") %in% res$studyId))
})


# Test lookup_id() -------------------------------------------------------
test_that("test lookup_id- works with sample without error", {
  skip_on_cran()
  skip_if(httr::http_error("www.cbioportal.org/api"))

  db_test <- "public"
  set_cbioportal_db(db = db_test)

  lookup_id <- c("P-0001453-T01-IM3", "P-0000004-T01-IM3", "TCGA-OR-A5JA")

  expect_no_error( x <- lookup_id(lookup_id = lookup_id,  base_url = 'www.cbioportal.org/api'))
  expect_warning( y <- lookup_id(lookup_id = c(lookup_id, "wrong"),
                                  base_url = 'www.cbioportal.org/api'))

  expect_equal(x, y)

})

test_that("test lookup_id- works with sample or patient error", {
  skip_on_cran()
  skip_if(httr::http_error("www.cbioportal.org/api"))

  db_test <- "public"
  set_cbioportal_db(db = db_test)

  expect_no_error(x <- lookup_id("P-0001453"))
  expect_no_error(y <- lookup_id("P-0001453-T01-IM3"))

  expect_gt(nrow(x), nrow(y))

})

test_that("test lookup_id- warns when sample/patient not found", {

  skip_on_cran()
  skip_if(httr::http_error("www.cbioportal.org/api"))

  db_test <- "public"
  set_cbioportal_db(db = db_test)

  lookup_id <- c("P-0001453-T01-IM3", "P-0000004-T01-IM3", "XXX")

  expect_warning( x <- lookup_id(lookup_id = lookup_id,  base_url = 'www.cbioportal.org/api'))

})
