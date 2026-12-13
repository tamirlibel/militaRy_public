plant_catalogue <- function(dir) {
  withr::local_options(militaRy.catalogue_dir = dir, .local_envir = parent.frame())
  fhs <- data.frame(
    military_id = paste0("mil_fhs_diva_diva2_", 1:3),
    provider_id = "fhs_diva",
    title = c("Försvarsplanering i Norden", "Logistics in Arctic operations", "Ledarskap och moral"),
    abstract = c("Studie av totalförsvar.", "Sea lines of communication and logistics.", NA),
    creator = c("Andersson, A", "Berg, B", "Carlsson, C"),
    year = c("2021", "2015", "2019"),
    language = c("swe", "eng", "swe"),
    thesis_level = c(
      "Självständigt arbete på avancerad nivå (masterexamen)",
      "Självständigt arbete på grundnivå (yrkesexamen)",
      "Självständigt arbete på grundnivå (kandidatexamen)"
    ),
    collection_titles = "Officersprogrammet (OP)",
    url_fulltext = c("https://fhs.diva-portal.org/1.pdf", "https://fhs.diva-portal.org/2.pdf", NA),
    stringsAsFactors = FALSE
  )
  nva <- data.frame(
    military_id = paste0("mil_nduc_nva_publication_", c("a", "b")),
    provider_id = "nduc_nva",
    title = c("Arctic security and Norwegian defence", "Cyber logistics report"),
    creation_year = c("2022", "2010"),
    language = c("http://lexvo.org/id/iso639-3/eng", "http://lexvo.org/id/iso639-3/nob"),
    nva_publication_type = c("DegreeMaster", "ReportResearch"),
    delivery_access_status = c("verified_direct_pdf", "no_public_files"),
    stringsAsFactors = FALSE
  )
  for (x in list(fhs, nva)) {
    p <- x$provider_id[1]
    .mp_write_catalogue_entry(
      list(documents = .mp_as_documents(x), records = x,
           meta = list(provider = p, fetched_at = format(Sys.time() - 3 * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                       schema_version = .mp_schema_version, n_documents = nrow(x), complete = TRUE, mode = "full")),
      .mp_catalogue_path(p, dir)
    )
  }
  invisible(dir)
}

quiet_search <- function(...) suppressWarnings(suppressMessages(search_documents(...)))

test_that("results are a plain tibble with readable provider codes", {
  plant_catalogue(withr::local_tempdir())
  res <- quiet_search(providers = c("FHS", "NDUC"))
  expect_identical(class(res), c("tbl_df", "tbl", "data.frame"))
  expect_setequal(res$provider, c("FHS", "NDUC"))
  expect_false("source_collection" %in% names(res))
  expect_equal(nrow(res), 5L)
  expect_equal(res$year, sort(res$year, decreasing = TRUE))
})

test_that("every search reports the cache it used and its age", {
  plant_catalogue(withr::local_tempdir())
  expect_message(search_documents(providers = "FHS"), "Searching cached catalogue: FHS \\(3 documents, fetched .*3 days old\\)")
})

test_that("all query words must match, in any searched field", {
  plant_catalogue(withr::local_tempdir())
  res <- quiet_search("arctic logistics", providers = c("FHS", "NDUC"))
  expect_equal(res$title, "Logistics in Arctic operations")
  expect_equal(nrow(quiet_search("arctic", providers = c("FHS", "NDUC"))), 2L)
})

test_that("quoted phrases match as phrases", {
  plant_catalogue(withr::local_tempdir())
  expect_equal(nrow(quiet_search('"sea lines"', providers = "FHS")), 1L)
  expect_equal(nrow(quiet_search('"lines sea"', providers = "FHS")), 0L)
})

test_that("matching ignores case and accents", {
  plant_catalogue(withr::local_tempdir())
  expect_equal(quiet_search("forsvarsplanering", providers = "FHS")$year, 2021L)
  expect_equal(quiet_search("TOTALFÖRSVAR", providers = "FHS")$year, 2021L)
  expect_equal(.mp_fold_text("År æble øl ß"), "ar aeble ol ss")
})

test_that("fields limit where the query is searched", {
  plant_catalogue(withr::local_tempdir())
  expect_equal(nrow(quiet_search("totalforsvar", fields = "title", providers = "FHS")), 0L)
  expect_equal(nrow(quiet_search("berg", fields = "authors", providers = "FHS")), 1L)
  expect_error(quiet_search("x", fields = "body"), "Unknown field")
})

test_that("facet filters narrow the results", {
  plant_catalogue(withr::local_tempdir())
  all <- c("FHS", "NDUC")
  expect_equal(nrow(quiet_search(providers = all, doc_type = "report")), 1L)
  expect_equal(nrow(quiet_search(providers = all, degree_level = "master")), 2L)
  expect_equal(quiet_search(providers = all, degree_level = "military_professional")$year, 2015L)
  expect_equal(nrow(quiet_search(providers = all, year_range = c(2019, NA))), 3L)
  expect_equal(nrow(quiet_search(providers = all, year_range = c(NA, 2015))), 2L)
  expect_equal(nrow(quiet_search(providers = all, language = "en")), 2L)
  expect_equal(nrow(quiet_search(providers = all, language = c("eng", "nb"))), 3L)
  expect_equal(nrow(quiet_search(providers = all, has_file = TRUE)), 3L)
  expect_equal(nrow(quiet_search(providers = all, has_file = FALSE)), 2L)
})

test_that("bad filter values are rejected clearly", {
  plant_catalogue(withr::local_tempdir())
  expect_error(quiet_search(doc_type = "pamphlet"), "doc_type must be")
  expect_error(quiet_search(degree_level = "phd"), "degree_level must be")
  expect_error(quiet_search(year_range = 2020), "two values")
  expect_error(quiet_search(year_range = c(2020, 2010)), "from <= to")
  expect_error(quiet_search(has_file = "yes"), "has_file")
  expect_error(quiet_search(providers = "not_a_provider"), "Unknown provider")
})

test_that("results can be filtered further with dplyr", {
  skip_if_not_installed("dplyr")
  plant_catalogue(withr::local_tempdir())
  res <- quiet_search(providers = c("FHS", "NDUC"))
  sub <- dplyr::filter(res, provider == "NDUC", year > 2015)
  expect_equal(sub$title, "Arctic security and Norwegian defence")
})

test_that("with no catalogue a script gets an error pointing to update_catalogue()", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  expect_error(search_documents("x", providers = "FAK"), 'update_catalogue\\(c\\("FAK"\\)\\)')
})

test_that("uncached providers are skipped with a warning", {
  plant_catalogue(withr::local_tempdir())
  expect_warning(
    res <- suppressMessages(search_documents(providers = c("FHS", "FAK"))),
    "Not searching FAK"
  )
  expect_equal(unique(res$provider), "FHS")
})

test_that("catalogues from an older schema are not used", {
  dir <- plant_catalogue(withr::local_tempdir())
  mpath <- .mp_catalogue_meta_path(.mp_catalogue_path("nduc_nva", dir))
  meta <- readRDS(mpath)
  meta$schema_version <- "0.1"
  saveRDS(meta, mpath)
  expect_warning(res <- suppressMessages(search_documents(providers = c("FHS", "NDUC"))), "Not searching NDUC")
  expect_false("NDUC" %in% res$provider)
})

test_that("list_providers shows readable codes and cached coverage", {
  plant_catalogue(withr::local_tempdir())
  lp <- list_providers()
  expect_s3_class(lp, "tbl_df")
  expect_equal(lp$provider, c("AUL", "USMCU", "FHS", "FNDU", "FAK", "NDUC"))
  fhs <- lp[lp$provider == "FHS", ]
  expect_true(fhs$cached)
  expect_equal(fhs$n_documents, 3L)
  expect_equal(fhs$years, "2015-2021")
  expect_equal(fhs$doc_types, "thesis")
  expect_equal(fhs$with_file, 0.67)
  expect_false(lp$cached[lp$provider == "AUL"])
  expect_true(is.na(lp$n_documents[lp$provider == "AUL"]))
})

test_that("interactive sessions are offered a harvest for missing providers", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  harvested <- NULL
  local_mocked_bindings(
    .mp_ask_menu = function(choices, title) {
      expect_match(title, "No local catalogue for FAK")
      1L
    },
    update_catalogue = function(providers, ...) {
      harvested <<- providers
      invisible(NULL)
    }
  )
  # The mocked harvest stores nothing, so the re-check still finds no catalogue.
  expect_error(.mp_ensure_catalogue("fak_esploro", ask = TRUE), "No local catalogue for FAK")
  expect_equal(harvested, "fak_esploro")
})

test_that("declining the harvest gives the same error as a script", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  local_mocked_bindings(.mp_ask_menu = function(choices, title) 2L)
  expect_error(.mp_ensure_catalogue("fak_esploro", ask = TRUE), "update_catalogue")
})

test_that("a successful offered harvest lets the search go ahead", {
  dir <- withr::local_tempdir()
  withr::local_options(militaRy.catalogue_dir = dir)
  local_mocked_bindings(
    .mp_ask_menu = function(choices, title) 1L,
    update_catalogue = function(providers, ...) {
      plant_catalogue(dir)
      invisible(NULL)
    }
  )
  expect_silent(info <- .mp_ensure_catalogue("fhs_diva", ask = TRUE))
  expect_true(info$cached)
})
