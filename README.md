# racket-optical

Archived snapshot of an older Racket GUI app for managing patient records and retinal image visits.

This repository is being preserved as historical reference while the application is rewritten elsewhere. The goal here is to keep the original source, schema, and basic launch workflow without publishing any patient data or generated artifacts.

## Included

- `retina.rkt`: main GUI entry point
- `database.rkt`, `patients.rkt`, `dates.rkt`: supporting modules
- `database_dir/patient_database.sql`: SQLite schema
- `retinal_image.png`: UI image asset
- `Retina`: small launcher script for `gracket`

## Excluded

- SQLite database contents
- retinal visit images
- visit notes
- compiled/editor-generated files

## Running

Requirements:

- Racket with `gracket`
- SQLite support from Racket's `db` library
- macOS if you want the existing `open` shell integration unchanged

Prepare a local working database and runtime directories:

```sh
mkdir -p database_dir image_data_dir text_data_dir
sqlite3 database_dir/patient_database.db < database_dir/patient_database.sql
```

Launch with:

```sh
./Retina
```

or:

```sh
gracket retina.rkt
```

## Notes

- This is intentionally a minimal cleanup, not a rewrite.
- The code still reflects its original structure and machine-era assumptions.
- Runtime data is intentionally kept out of version control.
