-- read with: .read patient_database.sql
-- save with: .save patient_database.db

-- compile with foreign key constraints
PRAGMA foreign_keys = ON;

CREATE TABLE patients (patient_id INTEGER,
firstname TEXT,
lastname TEXT,
dob TEXT,
gender TEXT,
archived INTEGER);

CREATE TABLE visits (visit_id INTEGER,
patient_id INTEGER,
d TEXT,
image_path TEXT,
notes TEXT,
archived INTEGER,
FOREIGN KEY(patient_id) REFERENCES patients(patient_id));
