sample_records <- function() {
  fhs <- data.frame(
    military_id = c("mil_fhs_diva_diva2_1", "mil_fhs_diva_diva2_2"),
    provider_id = "fhs_diva",
    title = c("Uppsats A", "Uppsats B"),
    creator = c("Andersson, A", "Berg, B"),
    year = c("2019", "2021"),
    language = c("swe", "eng"),
    thesis_level = c(
      "Självständigt arbete på grundnivå (yrkesexamen)",
      "Självständigt arbete på avancerad nivå (masterexamen)"
    ),
    collection_titles = c("Officersprogrammet (OP)", "Högre officersprogrammet (HOP)"),
    url_fulltext = c("https://fhs.diva-portal.org/smash/get/1.pdf", NA),
    full_record_url = c("https://fhs.diva-portal.org/1", "https://fhs.diva-portal.org/2"),
    collection_ids = c("fhs_diva_op", "fhs_diva_hop"),
    stringsAsFactors = FALSE
  )
  fndu <- data.frame(
    military_id = "mil_fndu_doria_handle_10024_1",
    provider_id = "fndu_doria",
    title = "Tutkielma",
    authors = "Virtanen, V",
    creation_year = "2015",
    language = "fi",
    thesis_level = "Esiupseerikurssin tutkielma",
    course_label = "Esiupseerikurssi 63",
    has_digital_claim = TRUE,
    url_landing = "https://www.doria.fi/handle/10024/1",
    collection_ids = "fndu_doria_theses",
    stringsAsFactors = FALSE
  )
  nduc <- data.frame(
    military_id = c("mil_nduc_nva_publication_a", "mil_nduc_nva_publication_b"),
    provider_id = "nduc_nva",
    title = c("Masteroppgave", "Rapport"),
    creation_year = c("2020", "2022"),
    language = c("http://lexvo.org/id/iso639-3/nob", "http://lexvo.org/id/iso639-3/eng"),
    nva_publication_type = c("DegreeMaster", "ReportResearch"),
    delivery_access_status = c("verified_direct_pdf", "no_public_files"),
    nva_record_url = c("https://nva.sikt.no/registration/a", "https://nva.sikt.no/registration/b"),
    collection_ids = "theses",
    stringsAsFactors = FALSE
  )
  list(fhs = fhs, fndu = fndu, nduc = nduc)
}

test_that("each provider normalises to the document schema", {
  recs <- sample_records()
  for (x in recs) {
    docs <- .mp_as_documents(x)
    expect_identical(names(docs), .mp_document_columns)
    expect_equal(nrow(docs), nrow(x))
    expect_silent(.mp_validate_documents(docs))
  }
})

test_that("mixed-provider input is split and recombined", {
  recs <- sample_records()
  cols <- unique(unlist(lapply(recs, names)))
  pad <- function(z) { z[setdiff(cols, names(z))] <- NA; z[cols] }
  mixed <- do.call(rbind, lapply(recs, pad))
  docs <- .mp_as_documents(mixed)
  expect_equal(sort(unique(docs$provider)), c("fhs_diva", "fndu_doria", "nduc_nva"))
  expect_equal(nrow(docs), 5L)
})

test_that("degree levels follow the agreed vocabulary", {
  recs <- sample_records()
  expect_equal(.mp_as_documents(recs$fhs)$degree_level, c("military_professional", "master"))
  expect_equal(.mp_as_documents(recs$fndu)$degree_level, "military_professional")
  expect_equal(.mp_as_documents(recs$nduc)$degree_level, c("master", NA))
})

test_that("doc types, programmes and organisations are filled", {
  recs <- sample_records()
  fndu <- .mp_as_documents(recs$fndu)
  expect_equal(fndu$programme, "Esiupseerikurssi")
  expect_equal(fndu$organisation, "Finnish National Defence University")
  expect_equal(fndu$country, "Finland")
  expect_equal(.mp_as_documents(recs$nduc)$doc_type, c("thesis", "report"))
})

test_that("languages, years, authors and file flags are normalised", {
  recs <- sample_records()
  fhs <- .mp_as_documents(recs$fhs)
  expect_equal(fhs$language, c("sv", "en"))
  expect_equal(fhs$year, c(2019L, 2021L))
  expect_equal(fhs$authors, c("Andersson, A", "Berg, B"))
  expect_equal(fhs$has_file, c(TRUE, FALSE))
  nduc <- .mp_as_documents(recs$nduc)
  expect_equal(nduc$language, c("nb", "en"))
  expect_equal(nduc$has_file, c(TRUE, FALSE))
  expect_equal(nduc$url_landing[1], "https://nva.sikt.no/registration/a")
})

test_that("language normaliser handles codes, URIs and tags", {
  expect_equal(
    .mp_normalise_language(c("eng", "EN-us", "sv", "http://lexvo.org/id/iso639-3/nno", "und", "", NA)),
    c("en", "en", "sv", "nn", NA, NA, NA)
  )
})

test_that("FNDU restricted-collection theses are not downloadable", {
  x <- sample_records()$fndu
  x <- rbind(x, x)
  x$military_id[2] <- "mil_fndu_doria_handle_10024_2"
  x$collection_ids[2] <- "fndu_doria_restricted_theses"
  x$url_fulltext <- "https://www.doria.fi/bitstream/10024/1/a.pdf"
  expect_equal(.mp_as_documents(x)$has_file, c(TRUE, FALSE))
  files <- .mp_adapter("fndu_doria")$files(x)
  expect_equal(files$military_id, "mil_fndu_doria_handle_10024_1")
})

test_that("FAK degree levels come from Esploro's own degree fields", {
  x <- data.frame(
    military_id = paste0("mil_fak_esploro_mms_", 1:5),
    provider_id = "fak_esploro",
    title = paste("Thesis", 1:5),
    resource_type = c("ETD-Graduate", "ETD-Undergraduate", "ETD-Doctoral (External)", "ETD-Graduate", "Journal article"),
    is_research_etd = c(TRUE, TRUE, TRUE, TRUE, FALSE),
    degree_program = c("Master i Militære Studier", "Den militære diplomuddannelse", NA, NA, NA),
    degree_level_raw = c("Graduate", "Undergraduate", NA, NA, NA),
    degree_name = c("Master i Militære Studier", "Den militære diplomuddannelse", "Ph.D.", NA, NA),
    collection_ids = c(NA, NA, NA, "ETDJSSC", "RDDCpublications"),
    stringsAsFactors = FALSE
  )
  docs <- .mp_as_documents(x)
  expect_equal(docs$doc_type, c(rep("thesis", 4), "article"))
  expect_equal(docs$degree_level, c("master", "military_professional", "doctoral", "master", NA))
  expect_equal(docs$programme[1:2], c("Master i Militære Studier", "Den militære diplomuddannelse"))
  expect_equal(docs$programme[4], "Thesis collection - Joint Senior Staff")
})

test_that("FAK falls back to the collection when a thesis has no degree fields", {
  x <- data.frame(
    military_id = c("mil_fak_esploro_mms_a", "mil_fak_esploro_mms_b"), provider_id = "fak_esploro",
    title = c("A", "B"), resource_type = c("ETD", "ETD"), is_research_etd = TRUE,
    collection_ids = c("ETDHO", "ETDJSSC"), stringsAsFactors = FALSE
  )
  expect_equal(.mp_as_documents(x)$degree_level, c("bachelor", "master"))
})

test_that("primo student papers are research papers unless marked as theses", {
  x <- data.frame(
    record_id = c("alma1", "alma2"), provider_id = "aul_primo", title = c("A", "B"),
    resource_type = c("book", "dissertation"), genre = c(NA, NA), has_digital_claim = TRUE,
    stringsAsFactors = FALSE
  )
  docs <- .mp_as_documents(x)
  expect_equal(docs$doc_type, c("research_paper", "thesis"))
  expect_match(docs$doc_id[1], "aul_primo")
})

test_that("validator rejects broken document tables", {
  docs <- .mp_as_documents(sample_records()$fhs)
  expect_error(.mp_validate_documents(docs[, -1]), "missing document columns")
  dup <- rbind(docs, docs)
  expect_error(.mp_validate_documents(dup), "duplicated doc_id")
  bad <- docs
  bad$doc_type[1] <- "pamphlet"
  expect_error(.mp_validate_documents(bad), "unknown doc_type")
})

test_that("empty input gives an empty valid table", {
  empty <- .mp_as_documents(sample_records()$fhs[0, ])
  expect_equal(nrow(empty), 0L)
  expect_identical(names(empty), .mp_document_columns)
})

test_that("restricted-collection check handles empty input", {
  expect_identical(.mp_fndu_doria_restricted(sample_records()$fndu[0, ]), logical())
})

test_that("Primo archival and audio-visual records are not research papers", {
  x <- data.frame(
    record_id = c("alma1", "alma2", "alma3"), provider_id = "usmcu_primo", title = c("A", "B", "C"),
    resource_type = c("book", "Archival Materials", "other"), format = c(NA, NA, "67.8 MB WAV"),
    genre = NA, has_digital_claim = TRUE, stringsAsFactors = FALSE
  )
  expect_equal(.mp_as_documents(x)$doc_type, c("research_paper", "other", "other"))
})
