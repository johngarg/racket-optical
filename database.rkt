#lang racket

(provide list-of-patient-ids-names-dobs db-vector->patient find-patient-by-name
         archive-patient! list-of-patient-names-dobs list-of-patient-names
         number-of-patients list-of-patients add-patient-to-db! find-patient-by-id
         number-of-patients-and-archived list-of-patients-and-archived
         new-patient-id new-visit-id add-visit-to-db! list-of-visits-for-patient
         db-vector->visit patient-already-exists? find-patient-by-id edit-patient-in-db!)

(require "patients.rkt")
(require "dates.rkt")
(require db)
(require racket/system)

;; path to database
;; CHANGE
;; (define path-to-database (path->complete-path (build-path (current-directory)
;;                                                           "Documents"
;;                                                           "racket-optical"
;;                                                           "database_dir"
;;                                                           "patient_database.db")))
(define path-to-database (build-path (current-directory)
                                     "database_dir"
                                     "patient_database.db"))

;; connect to database
(define db-con (sqlite3-connect #:database ;; "Documents/racket-optical/database_dir/patient_database.db"
                                path-to-database
                                #:mode 'read/write))

;; add a patient to the database
(define (add-patient-to-db! pat)
  (let ((id         (patient-id pat))
        (first-name (patient-first-name pat))
        (last-name  (patient-last-name pat))
        (dob        (patient-dob pat))
        (gender     (patient-gender pat))
        (archived?  (patient-archived? pat)))
    (query-exec db-con
                "insert into patients (patient_id, firstname, lastname, dob, gender, archived) values ($1, $2, $3, $4, $5, $6);"
                id first-name last-name dob gender archived?)))

;; add a patient to the database
(define (add-visit-to-db! vis)
  (let ((id         (visit-id vis))
        (patient-id (visit-patient-id vis))
        (d          (visit-d vis))
        (image      (visit-image vis))
        (notes      (visit-notes vis))
        (archived?  (visit-archived? vis)))
    (query-exec db-con
                "insert into visits (visit_id, patient_id, d, image_path, notes, archived) values ($1, $2, $3, $4, $5, $6);"
                id patient-id d image notes archived?)))

;; return the number of patients in the database including those that have been archived
(define (number-of-patients-and-archived)
  (length (query-rows db-con "select * from patients")))

;; return the number of unarchived patients in the database
(define (number-of-patients)
  (length (query-rows db-con "select * from patients where archived = $1;" 0)))

;; (define (find-patient-by-id pat)
;;   (query-rows db-con "select * from patients where patient_id = $1;" (patient-id pat)))

;; list all unarchived patients
(define (list-of-patients)
  (query-rows db-con "select * from patients where archived = $1" 0))

;; list all unarchived patients
(define (list-of-visits)
  (query-rows db-con "select * from visits"))

(define (list-of-visits-for-patient pat)
  (query-rows db-con "select visit_id, patient_id, d, image_path, notes from visits where patient_id = $1" (patient-id pat)))

;; list all patients (including those archived)
(define (list-of-patients-and-archived)
  (query-rows db-con "select * from patients"))

;; return a sorted list of strings containing patient info
(define (list-of-patient-names)
  (define names (map (λ (v) (string-append (vector-ref v 0) " " (vector-ref v 1)))
                     (query-rows db-con "select firstname, lastname from patients where archived = $1" 0)))
  (map (λ (y) (string-append (car y) " " (cadr y)))
       (sort (map (lambda (x) (string-split x " ")) names) #:key cadr string<?)))

;; return a list of strings containing patient info
(define (list-of-patient-names-dobs)
  (map (λ (v) (string-append (vector-ref v 0) " "
                             (vector-ref v 1) " "
                             (vector-ref v 2)))
       (query-rows db-con "select firstname, lastname, dob from patients where archived = $1" 0)))

;; return a list of strings containing patient info
(define (list-of-patient-ids-names-dobs)
  (map (λ (v) (string-append (number->string
                              (vector-ref v 0)) " "
                                                (vector-ref v 2) " "
                                                (vector-ref v 1) " "
                                                (vector-ref v 3)))
       (query-rows db-con "select patient_id, firstname, lastname, dob from patients where archived = $1" 0)))

;; return a list of vectors of matches to firstname (fn) and lastname (ln)
(define (find-patient-by-name fn ln)
  (query-rows db-con "select * from patients where firstname = $1 and lastname = $2 and archived = $3" fn ln 0))

;; find patient by patient_id
(define (find-patient-by-id id)
  (let ((lst (query-rows db-con "select * from patients where patient_id = $1 and archived = $2" id 0)))
    (if (= 1 (length lst))
        (car lst)
        (error "find-patient-id: non-unique patient id."))))

(define (patient-ids-vector)
  (list->vector (map (λ (x) (vector-ref x 0))
                     (query-rows db-con "select patient_id from patients"))))

(define (visit-ids-vector)
  (list->vector (map (λ (x) (vector-ref x 0))
                     (query-rows db-con "select visit_id from visits"))))

;; delete a patient
(define (archive-patient! pat)
  (query-exec db-con "update patients set archived = 1 where patient_id = $1;"
              (patient-id pat)))

;; delete all patient
(define (delete-all-patients)
  (query-exec db-con "delete from patients"))

;; delete all visits
(define (delete-all-visits)
  (query-exec db-con "delete from visits"))


;; convert database vector output into patient data type
(define (db-vector->patient db-vec)
  (let ((id (vector-ref db-vec 0))
        (fn (vector-ref db-vec 1))
        (ln (vector-ref db-vec 2))
        (dob (vector-ref db-vec 3))
        (gender (vector-ref db-vec 4))
        (archived (vector-ref db-vec 5)))
    (patient id fn ln dob gender archived)))

(define (db-vector->visit db-vec)
  (let ((id (vector-ref db-vec 0))
        (pat-id (vector-ref db-vec 1))
        (d (vector-ref db-vec 2))
        (image-path (vector-ref db-vec 3))
        (notes (vector-ref db-vec 4)))
    (visit id pat-id d image-path notes 0)))

;; checks to see if a vector of ints contains an int
(define (vec-contains? vec num)
  (if (= 0 (vector-length (vector-filter (λ (x) (= num x)) vec)))
      #f #t))

;; create a random six-digit number for the patient-id
(define (new-patient-id)
  (let ((candidate (random 100000 1000000)))
    (if (vec-contains? (patient-ids-vector) candidate)
        (new-patient-id)
        candidate)))

;; create a random seven-digit number for the patient-id
(define (new-visit-id)
  (let ((candidate (random 1000000 10000000)))
    (if (vec-contains? (visit-ids-vector) candidate)
        (new-visit-id)
        candidate)))

(define (patient-already-exists? fn ln dob gender)
  (let ([new-pat (list fn ln dob gender 0)])
    (if (= 0 (apply + (for/list ([pat (map rest (map vector->list (list-of-patients)))])
                        (if (equal? pat new-pat) 1 0))))
        #f
        #t)))

(define (edit-patient-in-db! pat fn ln dob gender)
  (let ((id (patient-id pat))
        (first-name fn)
        (last-name ln)
        (dob dob)
        (gender gender)
        (archived? 0))
    (query-exec db-con
                "update patients set firstname = $1, lastname = $2, dob = $3, gender = $4 where patient_id = $5;"
                first-name last-name dob gender id)))

;; TODO
(define (delete-all-images) '())
