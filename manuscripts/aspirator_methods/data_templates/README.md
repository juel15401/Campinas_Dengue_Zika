# Data templates for the aspirator manuscript

Fill in one row per record. `analysis/aspirator_summary.R` reads these four files.

## collections.csv (one row per timed aspirator collection)
| column | meaning |
|---|---|
| collection_id | unique ID, e.g. CR-0001 |
| setting | one of: Costa Rica, Puerto Rico, Colombia, Las Vegas |
| site_id | household or site ID (repeat visits share an ID) |
| date | YYYY-MM-DD |
| latitude, longitude | decimal degrees (WGS84) |
| location | indoor or peridomestic (use one row per location if both sampled) |
| n_collectors | number of people aspirating |
| minutes | minutes of aspiration (per collector) |
| device_id | aspirator unit ID |
| device_failures | number of failures that stopped this collection (0 if none) |
| failure_type | battery / switch / fan / cup / other (blank if none) |
| repaired_in_field | TRUE / FALSE (blank if no failure) |
| notes | free text |

Effort in person-minutes = n_collectors x minutes.

## specimens.csv (one row per collection x taxon x sex x abdominal status)
| column | meaning |
|---|---|
| collection_id | links to collections.csv |
| genus, species | e.g. Aedes, aegypti (use "sp." if not identifiable to species) |
| sex | F or M |
| abdominal_status | unfed / blood-fed / half-gravid / gravid / unscored (females); blank for males |
| identifiable_to_species | TRUE / FALSE |
| count | number of specimens |

Collections that caught nothing need no rows here; they are kept as zeros because counts start from collections.csv.

## bill_of_materials.csv
One row per component of one aspirator unit. Line cost = quantity x unit_cost_usd.

## comparators.csv
Commercial aspirators used for the cost comparison (list price, with or without battery and charger).
