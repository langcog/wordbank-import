# Changelog

## v3.5
### Updates
- Added language exposures for some datasets that contained such data but had not imported it (English American Byers, English American Edgin, English American Norming 2, Latvian Urek, English British UK-CDI); datasets containing hours of exposure data were converted to proportions by dividing by 84 (= 12 waking hours per day)
- Imported OZI-SF (as English Australian WG Short)
- Automatic upload is now selective for tables that changed
- Chai English Malaysian & Malay Malaysian had some child_ids that did two partial administrations; these were merged
- Forms that share children now share a `dataset_origin_name` and therefore a `child_id` (TEDS Twos/Threes; Edgin, Kapalkova, Tsuji Japanese, Fernald Outreach and Kristoffersen longitudinal WG/WS; Stolt short forms; Stolt long forms); `child_id` is now keyed by `dataset_origin_name` + `study_internal_id` only (langcog/wordbank#351)
- Import now reports `study_internal_id`s that recur across `dataset_origin_name`s (`export/cross_origin_study_ids.csv`)

### Bug fixes
- Fix NA vs empty string handling
- Fix English American Marchman TL2/TL3 mismatched fields

## v3.4
### Bug fixes
- Fix British English item definitions
- Fix some missing item responses

## v3.3
### Updates
- Some standardisation to item definitions for disambiguation and unilemmas for consistency.

## v3.2
### Updates
- Date of test information now added for datasets which had them in the data but which had not imported it yet.

## v3.1
### Bug fixes
- Some items in Mandarin (Beijing) WS had incorrect item definitions that are now fixed.

## v3.0
### Updates
- ASL, Dutch, and short form names are now rendered with numbers and spaces where appropriate (e.g., "FormOne" -> "Form 1")
- German -> German (German) in anticipation of German (Swiss)
- Import now makes stricter requirements on demographic matching for children with the same study_internal_id
  - When mismatches are due to NAs, they are filled (silent)
  - When mismatches are due to caregiver education, the max is taken (warning)
  - When mismatches are due to birth order, race, ethnicity, or sex, importers must now manually fix either the demographic variable or disambiguate the study_internal_id; with no other info this often means changing all values to NA (error)

### Bug fixes
- Bergman -> Bergmann
- Recombine JISH Arabic (Saudi) WS and WS Other
- Standardised format of contributors and citations
- Many small tweaks to data bugs (Alroqi, Blume, Woll, Bergmann Swingley, Kapalkova)
- Bergmann French (French) WG re-ingested as WS
- Tsuji Labvanced French (French) WS had comprehension and production swapped
- Arabic (Saudi) WS and Oxford CDIs have their age ranges fixed
- Trudeau French (Quebecois) has combine fixed for children ≥24m
