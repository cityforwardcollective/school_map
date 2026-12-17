# school_map

Builds `data/wisconsin_schools_data.csv`, the statewide school table behind
City Forward Collective's School Finder map (built by Big Lake Data).

## Yearly update

Run these steps in order when new Wisconsin School Report Cards are released.

### 1. Update `wisconsink12`

The scripts pull report card, assessment, enrollment and geocode data from the
`wisconsink12` package. Rebuild and reinstall it with the new year's data first.

### 2. Update the `wi_report_cards` repo first

`R/1_data_prep.R` reads the report card PDF links from
`../wi_report_cards/data/school_id_table.csv`. That table holds one school
year at a time, so if it has not been updated, every `rc_link` in the map
data is blank.

In `wi_report_cards`:

1. Set the new year in the scripts (`year=` in scripts 1 and 2,
   `school_year` in scripts 3 and 4).
2. Run scripts 1 through 5.
3. Render `index.qmd`, then commit and push so the PDF links are live on
   GitHub Pages.

### 3. Run this repo's scripts

1. `R/1_data_prep.R`: set `sy` to the new school year. Builds the statewide
   table and saves `data/internal/prepped_data_1.rda`.
2. `R/2_growth_rating.R`: adds `growth_rating`, using quintiles recomputed
   from the current year's statewide growth scores. Saves
   `data/internal/prepped_data_2.rda`.
3. `R/3_additional_campuses.R`: adds rows for schools with more than one
   campus and writes `data/wisconsin_schools_data.csv`.

### 4. Check and publish

- Row count is close to last year's, and `rc_link` is filled in.
- The campus rows printed at the end of script 3 have sensible coordinates.
- Commit and push, then let Big Lake Data know the data is updated.

## Schools with more than one campus

The state issues one report card per school, so each campus is a copy of the
school's row with its own id, name, grade band, address and coordinates.
Campuses are listed by hand in `data/additional_campuses.csv`:

| Column | Meaning |
|---|---|
| `parent_dpi_true_id` | The school's `dpi_true_id`. |
| `id_suffix` | Blank for the campus that keeps the school's id, address and coordinates. Otherwise appended to the id, e.g. `8011_8127_HS`. |
| `school_name` | Campus-specific name. |
| `grade_band` | Grade band served at the campus. |
| `address` | Campus address. |
| `lat`, `long` | Optional. Blank values are geocoded from `address`. |

Review this list each year: check that each school is still in the data and
that its campuses have not changed.

## Other notes

- Partnership schools are labeled Traditional Public School on the map.
- Columns are described in `data/data_dictionary.csv`.
