test_that("FNDU Doria collection registry supports all and named scopes", {
  reg <- mp_get_fndu_doria_collections()

  expect_true("fndu_doria_theses" %in% reg$collection_id)
  expect_true("fndu_doria_restricted_theses" %in% reg$collection_id)
  expect_equal(
    nrow(mp_filter_fndu_doria_theses(
      data.frame(collection_ids = c("fndu_doria_theses", "fndu_doria_restricted_theses"), stringsAsFactors = FALSE),
      collections = "restricted"
    )),
    1L
  )
})

test_that("FNDU Doria kk parser creates handle IDs and PDF candidates", {
  xml <- '<OAI-PMH><ListRecords><record><header><identifier>oai:www.doria.fi:10024/74181</identifier><datestamp>2018-04-12T12:12:47Z</datestamp><setSpec>com_10024_72633</setSpec><setSpec>col_10024_73992</setSpec></header><metadata><kk:metadata xmlns:kk="http://kk/1.0"><kk:identifier type="handle" value="10024/74181" /><kk:field schema="dc" element="contributor" qualifier="author" language="-" value="Luikku, Jari" /><kk:field schema="dc" element="date" qualifier="issued" language="-" value="2011-04" /><kk:field schema="dc" element="identifier" qualifier="kurssi" language="en" value="Esiupseerikurssi 63" /><kk:field schema="dc" element="title" language="en" value="Lahtonopeustutkan hyodyntaminen" /><kk:field schema="dc" element="type" qualifier="mpkktaso" language="en" value="Esiupseerikurssin tutkielma" /><kk:file bundle="ORIGINAL" href="https://www.doria.fi/bitstream/10024/74181/1/E4117_LuikkuJJ_EUK63.pdf" name="E4117_LuikkuJJ_EUK63.pdf" type="application/pdf" size="214932" checksum="13bb" /></kk:metadata></metadata></record></ListRecords></OAI-PMH>'

  out <- mp_prepare_fndu_doria_v1(xml, collection_id = "fndu_doria_theses", collection_label = "Theses")

  expect_equal(nrow(out), 1L)
  expect_equal(out$provider_id, "fndu_doria")
  expect_equal(out$provider_record_id, "10024/74181")
  expect_equal(out$provider_id_type, "handle")
  expect_equal(out$military_id, "mil_fndu_doria_handle_10024_74181")
  expect_equal(out$course_id, "Esiupseerikurssi 63")
  expect_equal(out$url_fulltext, "https://www.doria.fi/bitstream/10024/74181/1/E4117_LuikkuJJ_EUK63.pdf")
})

test_that("generic collection reader supports FNDU Doria artifacts", {
  export_dir <- file.path(tempdir(), "provider-fndu-doria")
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  expected <- data.frame(
    schema_version = "fndu_doria_v1",
    provider_id = "fndu_doria",
    military_id = "mil_fndu_doria_handle_10024_1",
    stringsAsFactors = FALSE
  )
  saveRDS(expected, file.path(export_dir, "fndu_doria_theses_v1_latest.rds"))

  actual <- mp_read_collection("fndu_doria_theses", export_dir = export_dir)

  expect_equal(actual, expected)
})
