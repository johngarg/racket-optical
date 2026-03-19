# racket-optical

Archived snapshot of an old Racket GUI app I wrote circa 2016 for managing patient records for retinal-image scans.

This repository is being preserved as a legacy reference; the application's complete (vibe-coded) rewrite can be found here: . 

## Running

Requirements:

- Racket with `gracket`
- SQLite support from Racket's `db` library
- macOS if you want the existing, hard-coded `open` shell integration unchanged

Prepare a local working database and runtime directories:

```sh
mkdir -p database_dir image_data_dir text_data_dir
sqlite3 database_dir/patient_database.db < database_dir/patient_database.sql
```

Launch with:

```sh
gracket retina.rkt
```

## License

MIT. See [LICENSE](LICENSE).
