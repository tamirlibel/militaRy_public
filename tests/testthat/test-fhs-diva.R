test_that("FHS DiVA officer-programme registry includes visible menu entries and HSU markers", {
  reg <- mp_get_fhs_diva_officer_programmes()

  expect_true("fhs_diva_op" %in% reg$collection_id)
  expect_true("fhs_diva_hop" %in% reg$collection_id)
  expect_true("fhs_diva_hsu" %in% reg$collection_id)
  expect_false(reg$visible_in_current_menu[reg$collection_id == "fhs_diva_hsu"])
})

test_that("FHS DiVA MODS mapper creates stable IDs and PDF candidates", {
  xml <- '<OAI-PMH><ListRecords><record><header><identifier>oai:DiVA.org:fhs-11631</identifier><datestamp>2025-09-29T06:55:00Z</datestamp><setSpec>studentThesis</setSpec></header><metadata><mods><genre authority="diva" type="publicationTypeCode">studentThesis</genre><name type="personal"><namePart type="family">Sandqvist</namePart><namePart type="given">Marcus</namePart><role><roleTerm type="code" authority="marcrelator">aut</roleTerm></role></name><titleInfo lang="swe"><title>11. Pansardivisionens motanfall</title><subTitle>En tillampning</subTitle></titleInfo><originInfo><dateIssued>2023</dateIssued></originInfo><identifier type="uri">https://urn.kb.se/resolve?urn=urn:nbn:se:fhs:diva-11631</identifier><subject lang="eng"><topic>Hogre officersprogrammet (HOP)</topic><genre>Educational program</genre></subject><location><url displayLabel="fulltext" note="free" access="raw object">https://fhs.diva-portal.org/smash/get/diva2:1771267/FULLTEXT01.pdf</url></location><recordInfo><recordIdentifier>diva2:1771267</recordIdentifier></recordInfo></mods></metadata></record></ListRecords></OAI-PMH>'

  out <- mp_prepare_fhs_diva_v1(xml)

  expect_equal(nrow(out), 1L)
  expect_equal(out$provider_id, "fhs_diva")
  expect_equal(out$provider_record_id, "1771267")
  expect_equal(out$provider_id_type, "diva2")
  expect_equal(out$military_id, "mil_fhs_diva_diva2_1771267")
  expect_equal(out$collection_ids, "fhs_diva_hop")
  expect_equal(out$url_fulltext, "https://fhs.diva-portal.org/smash/get/diva2:1771267/FULLTEXT01.pdf")
})

test_that("FHS DiVA HSU markers are detected from legacy programme metadata", {
  xml <- '<OAI-PMH><ListRecords><record><header><identifier>oai:DiVA.org:fhs-1</identifier></header><metadata><mods><titleInfo><title>Legacy staff paper</title></titleInfo><originInfo><dateIssued>2017</dateIssued></originInfo><subject><topic>Hogre stabsofficersutbildning (HSU)</topic><genre>Educational program</genre></subject><recordInfo><recordIdentifier>diva2:1</recordIdentifier></recordInfo></mods></metadata></record></ListRecords></OAI-PMH>'

  out <- mp_prepare_fhs_diva_v1(xml)

  expect_equal(out$collection_ids, "fhs_diva_hsu")
  expect_true(out$fhs_hsu_marker)
})

test_that("FHS DiVA parser handles multiline older MODS records", {
  xml <- '<OAI-PMH>
<ListRecords>
<record>
<header><identifier>oai:DiVA.org:fhs-137</identifier></header>
<metadata>
<mods>
<titleInfo>
<title>Att utbilda med uppdragstaktik</title>
</titleInfo>
<originInfo>
<dateIssued>2009</dateIssued>
</originInfo>
<subject lang="swe">
<topic>Yrkesofficersprogrammet (YOP)</topic>
<genre>Educational program</genre>
</subject>
<location>
<url displayLabel="fulltext" note="free" access="raw object">https://fhs.diva-portal.org/smash/get/diva2:273596/FULLTEXT01.pdf</url>
</location>
<recordInfo>
<recordIdentifier>diva2:273596</recordIdentifier>
</recordInfo>
</mods>
</metadata>
</record>
</ListRecords>
</OAI-PMH>'

  out <- mp_prepare_fhs_diva_v1(xml)

  expect_equal(out$provider_record_id, "273596")
  expect_equal(out$collection_ids, "fhs_diva_yop")
  expect_equal(out$url_fulltext, "https://fhs.diva-portal.org/smash/get/diva2:273596/FULLTEXT01.pdf")
})

test_that("generic collection reader supports FHS DiVA officer programme artifacts", {
  export_dir <- file.path(tempdir(), "provider-fhs-diva")
  dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
  expected <- data.frame(
    schema_version = "fhs_diva_v1",
    provider_id = "fhs_diva",
    military_id = "mil_fhs_diva_diva2_1",
    stringsAsFactors = FALSE
  )
  saveRDS(expected, file.path(export_dir, "fhs_diva_officer_programmes_v1_latest.rds"))

  actual <- mp_read_collection("fhs_diva_officer_programmes", export_dir = export_dir)

  expect_equal(actual, expected)
})

test_that("FHS DiVA filters support all and subcollection scopes", {
  records <- data.frame(
    military_id = paste0("mil_fhs_diva_diva2_", 1:4),
    collection_ids = c("fhs_diva_op", "fhs_diva_hop", "fhs_diva_hsu", "fhs_diva_hsu_t; fhs_diva_hsu"),
    stringsAsFactors = FALSE
  )

  expect_equal(nrow(mp_filter_fhs_diva_officer_programmes(records, "all")), 4L)
  expect_equal(mp_filter_fhs_diva_officer_programmes(records, "op")$military_id, "mil_fhs_diva_diva2_1")
  expect_equal(mp_filter_fhs_diva_officer_programmes(records, "hop")$military_id, "mil_fhs_diva_diva2_2")
  expect_equal(nrow(mp_filter_fhs_diva_officer_programmes(records, "hsu")), 2L)
  expect_equal(nrow(mp_filter_fhs_diva_officer_programmes(records, "current")), 2L)
  expect_equal(
    nrow(mp_filter_fhs_diva_officer_programmes(records, c("op", "hsu_t"))),
    2L
  )
})

