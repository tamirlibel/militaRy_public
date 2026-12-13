test_that("NDUC NVA collection registry supports metadata-first scopes", {
  reg <- mp_get_nduc_nva_collections()
  units <- mp_get_nduc_nva_units()

  expect_true("all" %in% reg$collection_id)
  expect_true("theses" %in% reg$collection_id)
  expect_true("degree_master" %in% reg$collection_id)
  expect_true("service_academies" %in% reg$collection_id)
  expect_true("air_force_academy" %in% reg$collection_id)
  expect_true("nduc_air_force_academy" %in% units$unit_id)
  expect_true("nduc_naval_academy" %in% units$unit_id)
  expect_true("nduc_military_academy" %in% units$unit_id)
  expect_true("nduc_cyber_academy" %in% units$unit_id)
})

test_that("NDUC NVA parser creates stable publication IDs and public file candidates", {
  hit <- list(
    identifier = "019929a588e4-5e13beda-3fb0-45f7-b724-37c6cef3b24f",
    id = "https://api.nva.unit.no/publication/019929a588e4-5e13beda-3fb0-45f7-b724-37c6cef3b24f",
    filesStatus = "hasPublicFiles",
    associatedArtifacts = list(
      list(identifier = "hidden", name = "dublin_core.xml", mimeType = "application/xml", type = "HiddenFile"),
      list(identifier = "5152b9e5-a23a-4182-b1f5-6f4f5b48ede9", name = "Hansen_Daasvatn_2022.pdf", mimeType = "application/pdf", size = "9349105", type = "OpenFile")
    ),
    additionalIdentifiers = list(
      list(sourceName = "brage@fhs", type = "HandleIdentifier", value = "https://hdl.handle.net/11250/3069262")
    ),
    entityDescription = list(
      mainTitle = "Modul for fjernstyring av lettbat",
      language = "http://lexvo.org/id/iso639-3/nob",
      publicationDate = list(year = "2022"),
      contributors = list(
        list(role = list(type = "Creator"), identity = list(name = "Lauritz Kloster Hansen")),
        list(role = list(type = "Creator"), identity = list(name = "Snorre Jorstad Daasvatn"))
      ),
      reference = list(
        publicationInstance = list(type = "DegreeBachelor", submittedDate = list(year = "2022")),
        publicationContext = list(type = "Degree", publisher = list(name = "Forsvarets hogskole"))
      )
    )
  )

  out <- .mp_parse_nduc_nva_hit(hit)

  expect_equal(out$provider_id, "nduc_nva")
  expect_equal(out$military_id, "mil_nduc_nva_publication_019929a588e4_5e13beda_3fb0_45f7_b724_37c6cef3b24f")
  expect_equal(out$provider_id_type, "publication")
  expect_equal(out$collection_ids, "degree_bachelor")
  expect_equal(out$downloadable_file_count, 1L)
  expect_match(out$url_fulltext, "/filelink/5152b9e5-a23a-4182-b1f5-6f4f5b48ede9", fixed = TRUE)

  files <- mp_expand_nduc_nva_file_candidates(out)
  expect_equal(nrow(files), 1L)
  expect_equal(files$nva_file_identifier, "5152b9e5-a23a-4182-b1f5-6f4f5b48ede9")
})

test_that("generic collection reader supports NDUC NVA artifacts and filters", {
  export_dir <- file.path(tempdir(), "provider-nduc-nva")
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  expected <- data.frame(
    schema_version = "nduc_nva_v1",
    provider_id = "nduc_nva",
    military_id = c("mil_nduc_nva_publication_1", "mil_nduc_nva_publication_2"),
    provider_record_id = c("1", "2"),
    nva_publication_type = c("DegreeMaster", "AcademicArticle"),
    stringsAsFactors = FALSE
  )
  saveRDS(expected, file.path(export_dir, "nduc_nva_v1_latest.rds"))

  actual <- mp_read_collection("nduc_nva", export_dir = export_dir)
  expect_equal(actual, expected)
  expect_equal(mp_filter_nduc_nva(actual, "theses")$provider_record_id, "1")
})

test_that("NDUC NVA filters support service academy unit scopes", {
  records <- data.frame(
    provider_id = "nduc_nva",
    military_id = paste0("mil_nduc_nva_publication_", 1:5),
    provider_record_id = as.character(1:5),
    nva_publication_type = rep("Lecture", 5),
    nduc_unit_ids = c(
      "nduc_air_force_academy",
      "nduc_naval_academy",
      "nduc_military_academy",
      "nduc_cyber_academy",
      "nduc_staff_college"
    ),
    stringsAsFactors = FALSE
  )

  expect_equal(nrow(mp_filter_nduc_nva(records, "service_academies")), 4L)
  expect_equal(mp_filter_nduc_nva(records, "air_force_academy")$provider_record_id, "1")
  expect_equal(mp_filter_nduc_nva(records, "naval_academy")$provider_record_id, "2")
  expect_equal(mp_filter_nduc_nva(records, "military_academy")$provider_record_id, "3")
  expect_equal(mp_filter_nduc_nva(records, "cyber_academy")$provider_record_id, "4")
})

test_that("NDUC NVA queue and file manifest use stable file identifiers", {
  records <- data.frame(
    military_id = "mil_nduc_nva_publication_pub-1",
    provider_id = "nduc_nva",
    provider_record_id = "pub-1",
    provider_id_type = "publication",
    title = "A title",
    creator = "A Creator",
    creation_year = "2024",
    url_fulltext = "https://api.nva.unit.no/publication/pub-1/filelink/file-1",
    nva_file_identifier = "file-1",
    nva_file_name = "paper.pdf",
    nva_file_mime_type = "application/pdf",
    stringsAsFactors = FALSE
  )

  cache <- tempfile()
  q <- mp_build_pdf_queue(records, provider = "nduc_nva", cache_dir = cache)
  expect_true(endsWith(q$target_file, "pub-1_file-1.pdf"))

  dir.create(dirname(q$target_file), recursive = TRUE, showWarnings = FALSE)
  writeBin(charToRaw("%PDF-1.7\nbody"), q$target_file)
  manifest <- mp_build_file_manifest(records, q$target_file, repository = "NDUC")

  expect_equal(manifest$record_military_id, records$military_id)
  expect_equal(manifest$provider_file_id, "file-1")
  expect_equal(manifest$file_military_id, "mil_nduc_nva_file_pub_1_file_1")
})
