# Providers and coverage

militaRy covers six organisations. Each publishes its documents in a
different repository system with its own vocabulary. This vignette
describes, for each one, what is harvested, how its labels are mapped to
the common columns (`doc_type`, `degree_level`, `programme`), and what
to expect about files. Figures are from harvests in November 2026.

## Overview

| Code | Organisation | Repository | Interface | Documents | Incremental updates |
|----|----|----|----|----|----|
| AUL | Air University | Primo | Primo JSON | tens of thousands | no |
| USMCU | Marine Corps University | Primo | Primo JSON | thousands | no |
| FHS | Swedish Defence University | DiVA | OAI-PMH | 2,239 | yes |
| FNDU | Finnish National Defence University | Doria | OAI-PMH | 3,120 | yes |
| FAK | Royal Danish Defence College | Esploro | Esploro REST | 4,096 | no |
| NDUC | Norwegian Defence University College | NVA | NVA REST API | 1,528 | no |

## Air University (AUL)

- **Scope:** the *Air University Research* collection in the Air
  University Library’s Primo catalogue and everything beneath it:
  student research papers, theses and reports from the Air War College,
  Air Command and Staff College, the School of Advanced Air and Space
  Studies and other schools. Other parts of the library catalogue
  (videos, official publications, podcasts) are not harvested.
- **Document types:** Primo describes most student papers as books; they
  become `research_paper`. Records marked as academic theses or
  dissertations become `thesis`, and technical or annual reports become
  `report`.
- **Degree level:** not recorded in the catalogue, so it is `NA`.
- **Programme:** the school or collection name.
- **Files:** each record’s files are found through Primo’s delivery
  service when you download; most research papers have a public PDF.

## Marine Corps University (USMCU)

- **Scope:** the *MCU Student Papers* collection and its sub-collections
  (Command and Staff College, School of Advanced Warfighting, Marine
  Corps War College and others). The library’s oral-history recordings,
  newspapers and commemorative books are not harvested.
- **Mapping:** as for AUL. Archival and audio-visual records become
  `other`.
- **Files:** only PDFs are downloaded; audio files are reported as
  `no_file`.

## Swedish Defence University (FHS)

- **Scope:** student theses in the university’s DiVA repository,
  harvested through OAI-PMH, restricted to the officer programmes
  (Officersprogrammet, Högre officersprogrammet, Chefsprogrammet, Högre
  stabsofficersutbildning and their predecessors).
- **Document type:** `thesis`.
- **Degree level:** from DiVA’s thesis level. *Kandidatexamen* is
  `bachelor`, *magisterexamen* and *masterexamen* are `master`, and the
  officer degree (*yrkesexamen*) is `military_professional`.
- **Programme:** the officer programme.
- **Files:** almost every record has a public PDF.

## Finnish National Defence University (FNDU)

- **Scope:** the university’s public and restricted thesis collections
  in Doria, harvested through OAI-PMH.
- **Document type:** `thesis`.
- **Degree level:** *pro gradu* theses are `master` and bachelor’s
  theses `bachelor`; theses from the staff officer course
  (*esiupseerikurssi*) and the general staff officer course
  (*yleisesikuntaupseerikurssi*) are `military_professional`.
- **Programme:** the course, without the cohort number (for example
  *Esiupseerikurssi*).
- **Files:** theses in the restricted collection are in the catalogue
  but have `has_file = FALSE`. Doria lists a file link for them, but it
  leads to a login page, and militaRy does not log in.

## Royal Danish Defence College (FAK)

- **Scope:** all research outputs of the college in its Esploro portal:
  theses and the college’s own publications.
- **Document types:** from Esploro’s asset type: theses, articles,
  books, book chapters and reports; anything else becomes `other`.
- **Degree level:** from each thesis’s own degree fields. The Master of
  Military Studies (*Master i Militære Studier*, a 60 ECTS master’s
  degree at level 7) is `master`; the officer academies’ professional
  bachelor is `bachelor`; the military diploma (*Den militære
  diplomuddannelse*) is `military_professional`; PhD theses are
  `doctoral`.
- **Programme:** the degree programme named in the record.
- **Files:** about a quarter of the records have a public file; many
  publications are listed with a link to an external website instead.
- **Harvest time:** Esploro needs one request per record, so a full
  harvest takes about half an hour.

## Norwegian Defence University College (NDUC)

- **Scope:** degree theses (bachelor, master, PhD) and reports
  registered in NVA, the Norwegian research archive, for the college and
  its units. Other NVA output types, such as media interviews and
  lectures, are not harvested.
- **Document type:** `thesis` or `report`.
- **Degree level:** from NVA’s publication type.
- **Programme:** the college unit, where NVA records it.
- **Files:** public files are fetched through NVA’s file links at
  download time.

## Requesting another organisation

To suggest another PME organisation, use the *Request a new provider*
form on the [issue
tracker](https://github.com/tamirlibel/militaRy_public/issues). An
organisation can be added when its repository offers an open interface
(such as OAI-PMH or a documented API) that can be used without logging
in or getting past access controls.
