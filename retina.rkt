#lang racket/gui

(require "patients.rkt")
(require "dates.rkt")
(require mrlib/path-dialog)
(require racket/system)
(require racket/draw)

;; TODO add archive visit and unarchive both patient and visit functionality.
;; TODO maybe under 'archive' menu-bar?

;; CHANGE
(define image-data-dir
  (build-path (current-directory) "image_data_dir/"))
(define txt-data-dir
  (build-path (current-directory) "text_data_dir/"))
;; (define image-data-dir (string->path "Documents/racket-optical"))

(define
  (delete-children object (id #f))
  (send
   object
   change-children
   (λ (x)
     (if id
         (filter
          (λ (widget)
            (not (eq? (send widget ___get-guiml-name) id)))
          x) '()))))

; Make a frame by instantiating the frame% class
(define frame (new frame% [label "Northcote Optical – BSMC – Patient Management System"]
                   [width 700]
                   [height 500]
                   [border 10]
                   [alignment '(center top)]))

(send frame create-status-line)
(send frame set-status-text "Connecting to patient database...")
(require "database.rkt")
(send frame set-status-text "Connection to patient database successful.")

; Make a static text message in the frame
(define msg (new message% [parent frame]
                 [label "Welcome, Jim!"]))

(define panel (new panel%
                   [parent frame]
                   [alignment '(center center)]))

(define retinal-image-open
  (new message% [parent panel]
       [label
        (make-object bitmap%
                     (path->complete-path ;; CHANGE
                      ;; "Documents/racket-optical/retinal_image.png"
                      "retinal_image.png"))]))

(define menu-bar (new menu-bar% (parent frame)))

(define patient-menu (new menu%
                          (label "&Patient")
                          (parent menu-bar)))

(define (proc-string-input str)
  (string-upcase (string-normalize-spaces (string-trim str))))

(define (new-patient-handler)
  (begin
    (delete-children frame)
    (define new-patient-msg (new message% [parent frame]
                                 [label "New Patient"]))
    (define first-name-panel (new horizontal-panel% [parent frame]))
    (define first-name-field (new text-field%
                                  (label "First Name")
                                  (parent first-name-panel)
                                  (init-value "")))
    (define last-name-panel (new horizontal-panel% [parent frame]))
    (define last-name-field (new text-field%
                                 (label "Last Name")
                                 (parent last-name-panel)
                                 (init-value "")))
    (define gender-panel (new horizontal-panel% [parent frame]))
    (define gender-radio-box (new radio-box%
                                  (label "Gender")
                                  (parent gender-panel)
                                  (choices (list "M" "F"))))
    (define dob-panel (new horizontal-panel% [parent frame]))
    (define dob-day-choice (new choice%
                                (label "Date of Birth ")
                                (parent dob-panel)
                                (choices day-list)))
    (define dob-month-choice (new choice%
                                  (label "")
                                  (parent dob-panel)
                                  (choices month-list)))
    (define dob-year-choice (new choice%
                                 (label "")
                                 (parent dob-panel)
                                 (choices year-list)))
    (new button%
         [parent frame]
         [label "Create New Patient!"]
         [callback
          (λ (button event)
            (let ((fn (proc-string-input (send first-name-field get-value)))
                  (ln (proc-string-input (send last-name-field get-value)))
                  (dob (string-append (send dob-day-choice get-string-selection) "/"
                                      (send dob-month-choice get-string-selection) "/"
                                      (send dob-year-choice get-string-selection)))
                  (gender (if (= 0 (send gender-radio-box get-selection)) "M" "F")))
              (define (print-new-patient-success-message)
                (send frame set-status-text
                      (string-append "Patient data for " fn " " ln " was saved!")))
              (define new-patient (patient (new-patient-id) fn ln dob gender 0))
              (if (patient-already-exists? fn ln dob gender)
                  (send frame set-status-text "Error: Patient with same name and DOB exists in database already. Information not saved.")
                  (begin
                    (add-patient-to-db! new-patient)
                    (print-new-patient-success-message)))))])

    (define last-row
      (new horizontal-panel%
           [parent frame]
           [stretchable-height #t]
           [min-height 200]))
    '()))

(new menu-item%
     (label "&New Patient")
     (parent patient-menu)
     (callback (lambda (menu-item event)
                 (new-patient-handler))))

(define (edit-patient-handler pat)
  (begin
    (delete-children frame)
    (define edit-patient-msg (new message% [parent frame]
                                  [label "Edit Patient"]))
    (define first-name-panel (new horizontal-panel% [parent frame]))
    (define first-name-field (new text-field%
                                  (label "First Name")
                                  (parent first-name-panel)
                                  (init-value (patient-first-name pat))))
    (define last-name-panel (new horizontal-panel% [parent frame]))
    (define last-name-field (new text-field%
                                 (label "Last Name")
                                 (parent last-name-panel)
                                 (init-value (patient-last-name pat))))
    (define gender-panel (new horizontal-panel% [parent frame]))
    (define gender-radio-box (new radio-box%
                                  (label "Gender")
                                  (parent gender-panel)
                                  (choices (list "M" "F"))
                                  (selection 1)))
    (send gender-radio-box set-selection (if (string=? (patient-gender pat) "M")
                                             0
                                             1))
    (define dob-panel (new horizontal-panel% [parent frame]))
    (define dob-day-choice (new choice%
                                (label "Date of Birth ")
                                (parent dob-panel)
                                (choices day-list)
                                (selection 1)))
    (send dob-day-choice set-selection (extract-day-index (patient-dob pat)))
    (define dob-month-choice (new choice%
                                  (label "")
                                  (parent dob-panel)
                                  (choices month-list)
                                  (selection 1)))
    (send dob-month-choice set-selection (extract-month-index (patient-dob pat)))
    (define dob-year-choice (new choice%
                                 (label "")
                                 (parent dob-panel)
                                 (choices year-list)
                                 (selection 1)))
    (send dob-year-choice set-selection (extract-year-index (patient-dob pat)))
    (new button%
         [parent frame]
         [label "Edit Patient!"]
         [callback
          (λ (button event)
            (let ((fn (proc-string-input (send first-name-field get-value)))
                  (ln (proc-string-input (send last-name-field get-value)))
                  (dob (string-append (send dob-day-choice get-string-selection) "/"
                                      (send dob-month-choice get-string-selection) "/"
                                      (send dob-year-choice get-string-selection)))
                  (gender (if (= 0 (send gender-radio-box get-selection)) "M" "F")))
              (define (print-edit-patient-success-message)
                (send frame set-status-text
                      (string-append "Patient data for " fn " " ln " was edited!")))
              (begin
                (edit-patient-in-db! pat fn ln dob gender)
                (print-edit-patient-success-message))))])

    (define last-row
      (new horizontal-panel%
           [parent frame]
           [stretchable-height #t]
           [min-height 200]))
    '()))

;; open a separate list-box frame which loads patients into the main frame
(define (load-patient-handler)
  (define note-changes-button-exists? 1)
  (define lopind (list-of-patient-ids-names-dobs))
  (define load-frame (new frame% [label "Patient List"]
                          [width 300]
                          [height 500]
                          [border 10]))
  (define load-msg (new message% [parent load-frame]
                        [label "Load Patient"]))
  (define load-list-panel (new vertical-panel% [parent load-frame]))
  (define load-list-box (new list-box%
                             (label "")
                             (parent load-list-panel)
                             (choices (sorted-by-lastname lopind))
                             (style (list 'single
                                          'column-headers))
                             (columns (list "Choose a patient to load."))))
  (new button%
       [parent load-frame]
       [label "Load Patient!"]
       [callback
        (λ (button event)
          (define selected-patient-info-string
            (vector-ref (list->vector (sorted-by-lastname lopind))
                        (car (send load-list-box get-selections))))
          (define selected-patient-info-vector
            (list->vector (string-split selected-patient-info-string " ")))
          (let ((id  (vector-ref selected-patient-info-vector 0))
                (ln  (vector-ref selected-patient-info-vector 1))
                (fn  (vector-ref selected-patient-info-vector 2))
                (dob (vector-ref selected-patient-info-vector 3)))
            (define loading-patient (db-vector->patient (find-patient-by-id id)))
            (delete-children frame)
            (send frame set-status-text (string-append "Data for " fn " " ln " loaded."))
            (define load-msg (new message% [parent frame]
                                  [label (string-append fn " " ln)]))
            (define load-row
              (new horizontal-panel%
                   [parent frame]
                   [border 10]))
            (define left-panel (new horizontal-panel%
                                    (parent load-row)))
            (define left-left-panel
              (new vertical-panel%
                   [parent left-panel]
                   [alignment '(left top)]))
            (define left-group-box-panel (new group-box-panel%
                                              (parent left-left-panel)
                                              (label "Patient Information")
                                              (border 10)
                                              (alignment '(left top))))
            (define (patient-info lp)
              (string-append
               "Patient ID: " (number->string (patient-id lp)) "\n"
               "Name: " (string-append (patient-first-name lp) " " (patient-last-name lp)) "\n"
               "Date of Birth: " (patient-dob lp) "\n"
               "Gender: " (patient-gender lp)))
            (define patient-info-msg (new message%
                                          [parent left-group-box-panel]
                                          [label (patient-info loading-patient)]))
            (define edit-patient-info-button
              (new button%
                   [parent left-group-box-panel]
                   [label "Edit Patient Information"]
                   [callback
                    (λ (button event)
                      (edit-patient-handler loading-patient))]))
            (define right-panel (new horizontal-panel%
                                     (parent load-row)))
            (define visits-panel
              (new vertical-panel%
                   [parent right-panel]
                   [alignment '(right bottom)]))
            (define past-visits-group-box
              (new group-box-panel%
                   [parent visits-panel]
                   [label "Past Visits"]
                   [alignment '(center top)]
                   [border 10]))
            (define new-visit-group-box
              (new group-box-panel%
                   [parent visits-panel]
                   [label "New Visit"]
                   [alignment '(center center)]
                   [border 10]))
            (define left-down-group-box
              (new group-box-panel%
                   [parent left-left-panel]
                   [label "Notes"]
                   [alignment '(center top)]
                   [border 10]))
            (define editor-canvas (new editor-canvas%
                                       (parent left-down-group-box)
                                       (label "Image Notes")
                                       (style '(hide-hscroll
                                                hide-vscroll))))
            (define text (new text%
                              [auto-wrap #t]))
            (send text set-max-undo-history 1000)
            (send text insert "No image loaded...")
            (send editor-canvas set-editor text)
            (define (visits-info lp) (map db-vector->visit (list-of-visits-for-patient lp)))
            (define (format-visit v) (let ((visit-id (visit-id v))
                                           (patient-id (visit-patient-id v))
                                           (d (visit-d v))
                                           (image-path (visit-image v))
                                           (notes (visit-notes v)))
                                       (string-append "Image ID: " (number->string visit-id) " "
                                                      "Date: " d)))
            (define past-visits-list-box (new list-box%
                                              (label "")
                                              (parent past-visits-group-box)
                                              (choices (map format-visit (visits-info loading-patient)))
                                              (style (list 'single
                                                           'column-headers))
                                              (columns (list "Choose a previous visit."))))
            (define past-visits-second-row (new horizontal-panel%
                                                [parent past-visits-group-box]
                                                ;; [label ""]
                                                [alignment '(center center)]))
            (define save-changes-panel (new horizontal-panel%
                                            [parent left-down-group-box]
                                            [alignment '(center bottom)]
                                            ;; [style '(deleted)]
                                            ))
            (define visit-pending? #f)
            (define load-previous-image-button
              (new button%
                   [parent past-visits-group-box]
                   [label "Load Image"]
                   [callback
                    (λ (button event)
                      (if visit-pending? (send frame set-status-text "End pending visit to load a previous image.")
                          (begin
                            (delete-children save-changes-panel)
                            (let ((index (car (send past-visits-list-box get-selections))))
                              (send
                               frame
                               set-status-text
                               (string-append
                                "Visit "
                                (cadr
                                 (string-split
                                  (car
                                   (string-split
                                    (vector-ref
                                     (vector-ref
                                      (list->vector (list-of-visits-for-patient loading-patient))
                                      index)
                                     3)
                                    "."))
                                  "_"))
                                " image and notes loaded!"))
                              (let ((chosen-visit-image-path
                                     (string-append (path->string image-data-dir)
                                                    (vector-ref
                                                     (vector-ref
                                                      (list->vector (list-of-visits-for-patient loading-patient))
                                                      index)
                                                     3)))
                                    (chosen-visit-notes-path
                                     (string-append (path->string txt-data-dir)
                                                    (vector-ref
                                                     (vector-ref
                                                      (list->vector (list-of-visits-for-patient loading-patient))
                                                      index)
                                                     4))))
                                ;; should work on windows...
                                ;; (shell-execute "open" chosen-visit-image-path "" (current-directory) 'sw_shownormal)
                                (system (string-append "open " chosen-visit-image-path))
                                (send text erase)
                                (send text insert (file->string chosen-visit-notes-path
                                                                #:mode 'text))
                                (define save-notes-changes-button
                                  (new button%
                                       [parent save-changes-panel]
                                       [label "Save Changes"]
                                       [callback
                                        (λ (button event)
                                          (define reading (open-output-file chosen-visit-notes-path
                                                                            #:mode 'text
                                                                            #:exists 'replace))
                                          (display  (send text get-text) reading)
                                          (close-output-port reading)
                                          ;; (send save-changes-panel delete-child save-notes-changes-button)
                                          (send text erase)
                                          (send frame set-status-text "Changes saved!")
                                          (send text insert "No image loaded..."))]))
                                '())))))]))
            (define image-path-dialog (new path-dialog%
                                           [existing? #t]
                                           ;; add image filter?
                                           ;; [filters (list (list "My Documents" "*.docx")
                                           ;;                (list "Text Files" "*.txt"))]
                                           ))
            (define upload-retinal-image (new button%
                                              [parent new-visit-group-box]
                                              [label "Upload Retinal Image"]
                                              [callback
                                               (λ (button event)
                                                 (if visit-pending? (send frame set-status-text "End pending visit to upload another image.")
                                                     (begin
                                                       (delete-children save-changes-panel)
                                                       (let ((visit-id (new-visit-id)))
                                                         (define path-to-image (send image-path-dialog run))
                                                         (define new-image-name
                                                           (string-append
                                                            (number->string (patient-id loading-patient))
                                                            "_"
                                                            (number->string visit-id) "."
                                                            (cadr (string-split (path->string path-to-image) "."))))
                                                         (define new-image-path (build-path image-data-dir
                                                                                            new-image-name))
                                                         (copy-file path-to-image new-image-path)
                                                         (send text erase)
                                                         (send text insert "No notes yet...")
                                                         (send editor-canvas set-editor text)
                                                         (system (string-append "open " (path->string new-image-path)))
                                                         (send frame
                                                               set-status-text
                                                               (string-append "Visit "
                                                                              (number->string visit-id)
                                                                              " pending..."))
                                                         (set! visit-pending? #t)
                                                         (define submit-visit-button
                                                           (new button%
                                                                [parent new-visit-group-box]
                                                                [label "Submit Visit"]
                                                                [callback
                                                                 (λ (button event)
                                                                   (set! visit-pending? #f)
                                                                   (define new-txt-name (string-append
                                                                                         (number->string (patient-id loading-patient))
                                                                                         "_"
                                                                                         (number->string visit-id) ".txt"))
                                                                   (define txt-file-path (build-path txt-data-dir
                                                                                                     new-txt-name))
                                                                   (define out (open-output-file txt-file-path
                                                                                                 #:mode 'text
                                                                                                 #:exists 'replace))
                                                                   (display (send text get-text) out)
                                                                   (close-output-port out)
                                                                   (define new-visit (visit visit-id
                                                                                            (patient-id loading-patient)
                                                                                            (my-time-stamp)
                                                                                            new-image-name
                                                                                            new-txt-name
                                                                                            0))
                                                                   (add-visit-to-db! new-visit)
                                                                   (send frame set-status-text
                                                                         (string-append "Retinal image "
                                                                                        (path->string new-image-path)
                                                                                        " uploaded!"))
                                                                   (send past-visits-list-box set
                                                                         (map format-visit (visits-info loading-patient)))
                                                                   (send text erase)
                                                                   (send text insert "No image loaded...")
                                                                   (send new-visit-group-box delete-child submit-visit-button)
                                                                   (send new-visit-group-box delete-child cancel-visit-button)
                                                                   '())]))
                                                         (define cancel-visit-button
                                                           (new button%
                                                                [parent new-visit-group-box]
                                                                [label "Cancel Visit"]
                                                                [callback
                                                                 (λ (button event)
                                                                   (set! visit-pending? #f)
                                                                   (send text erase)
                                                                   (send text insert "No image loaded...")
                                                                   (send new-visit-group-box delete-child submit-visit-button)
                                                                   (send new-visit-group-box delete-child cancel-visit-button)
                                                                   (send frame set-status-text (string-append "Visit "
                                                                                                              (number->string visit-id)
                                                                                                              " cancelled!")))]))
                                                         '()))))]))
            '()))])
  (send load-frame show #t))

(new menu-item%
     (label "&Load Patient")
     (parent patient-menu)
     (callback (lambda (menu-item event)
                 (load-patient-handler))))

(define (archive-patient-handler)
  (delete-children frame)
  (define archive-patient-msg (new message% [parent frame]
                                   [label "Archive Patient"]))
  (define lopind (list-of-patient-ids-names-dobs))
  (define list-panel (new vertical-panel%
                          [parent frame]
                          [border 10]))
  (define pat-list-box (new list-box%
                            (label "")
                            (parent list-panel)
                            (choices (sorted-by-lastname lopind))
                            (style (list 'single
                                         'column-headers))
                            (columns (list "Choose a patient to archive."))))
  (define archive-button (new button%
                              [parent frame]
                              [label "Archive Patient!"]
                              [callback
                               (λ (button event)
                                 (define selected-patient-info-string
                                   (vector-ref (list->vector (sorted-by-lastname lopind))
                                               (car (send pat-list-box get-selections))))
                                 (define selected-patient-info-vector
                                   (list->vector (string-split selected-patient-info-string " ")))
                                 (let ((id  (vector-ref selected-patient-info-vector 0))
                                       (ln  (vector-ref selected-patient-info-vector 1))
                                       (fn  (vector-ref selected-patient-info-vector 2))
                                       (dob (vector-ref selected-patient-info-vector 3)))
                                   (define archiving-patient (db-vector->patient (find-patient-by-id id)))
                                   (archive-patient! archiving-patient)
                                   (set! lopind (list-of-patient-ids-names-dobs))
                                   (archive-patient-handler)
                                   (send frame set-status-text
                                         (string-append "Patient " fn " " ln " has been archived!"))))])) '())

(new menu-item%
     (label "&Archive Patient")
     (parent patient-menu)
     (callback (lambda (menu-item event)
                 (archive-patient-handler))))

(define m-edit (new menu% [label "Edit"] [parent menu-bar]))
(append-editor-operation-menu-items m-edit #f)

; Show the frame by calling its show method
(send frame show #t)
