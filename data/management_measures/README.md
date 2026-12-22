# Fisheries management measures, Western Mediterranean (GSA 1-11), 1995-2026

Edit these tables to add or correct measures. The code (`WMed-EwEbuilder/lib_management_measures.R`) only reads them.
Check them after any edit: `source("WMed-EwEbuilder/lib_management_measures.R"); mgmt_check(mgmt_read())`.

| File | One row per | Key columns |
|---|---|---|
| `regulations.csv` | legal act | `regulation_id`, reference, authority, `legally_binding` (yes / no / voluntary), adoption, entry into force, end, `repealed_by`, official URL, `verified_on` |
| `measures.csv` | measure and version | `measure_id`, `version`, `supersedes`, `regulation_id`, article, category (A effort, B catch, C spatial and temporal, D technical, E species, F other), country, GSA, fleet, gear, species, start and end, `ewe_variable`, `documented_or_assumed`, `data_confidence` |
| `spatial_rules.csv` | spatial footprint | rule (`coast_band`, `depth_band`, `habitat`, `polygon`) and its limits (nm, m), gears, restriction type |
| `spatial_features.geojson` | polygon from legal coordinates | same `spatial_id` as in `spatial_rules.csv` (CRS84) |

Rules
- `;` separates columns, `|` separates several values in one cell (`ES|FR|IT`). Do not use `;` inside a text.
- Dates: `YYYY-MM-DD`, or `YYYY` / `YYYY-MM` when only that is known (say which in `*_precision`). Empty `end_date` = in force.
- A change to a measure is a new row: the same `measure_id` with the next `version`, or a new id with `supersedes` pointing at the old one. Never overwrite the old row.
- Every regulation needs an official URL (EUR-Lex, GFCM, FAOLEX, national gazette). Secondary summaries only to find the act, not as its source; say so in the notes.
- Fleets: EwE fleet types (bottom trawlers, midwater trawlers, purse seiners, set longliners, drifting longliners, artisanal, recreational) or `all`. Countries: ES, FR, IT, MA, DZ, TN.
- Gears: FAO ISSCFG codes (OTB, PTB, TBB, OTM, PTM, PS, SB, SV, LLS, LLD, GNS, GTR, DRB).
- Not every protected area restricts fishing: enter only restrictions written in a fisheries act.
