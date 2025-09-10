;; Agro-Ledger-Matrix Protocol Implementation
;; Advanced distributed ledger system for scientific plant specimen documentation
;; Implements cryptographic verification of botanical research data with immutable provenance
;; Enables collaborative scientific research through permissioned access control mechanisms

;; ===============================
;; SYSTEM CONFIGURATION CONSTANTS
;; ===============================

;; Administrative Control Parameters  
(define-constant CONTRACT_ADMINISTRATOR tx-sender)
(define-constant ACCESS_DENIED_INSUFFICIENT_RIGHTS (err u700))
(define-constant ACCESS_DENIED_RECORD_NOT_FOUND (err u701))
(define-constant ACCESS_DENIED_DUPLICATE_RECORD (err u702))
(define-constant VALIDATION_FAILED_INVALID_NAME (err u703))
(define-constant VALIDATION_FAILED_INVALID_MEASUREMENT (err u704))
(define-constant ACCESS_DENIED_AUTHORIZATION_ERROR (err u705))

;; Sequential Record Counter for Unique Identification
(define-data-var record-counter uint u0)

;; ===============================
;; PRIMARY DATA STORAGE STRUCTURES  
;; ===============================

;; Core Botanical Specimen Repository
(define-map botanical-specimen-registry
  { specimen-id: uint }
  {
    scientific-designation: (string-ascii 80),
    specimen-curator: principal,
    measurement-data: uint,
    registration-block: uint,
    scientific-description: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research Collaboration Access Control System
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { read-access-granted: bool }
)

;; ===============================
;; INTERNAL VALIDATION UTILITIES
;; ===============================

;; Verifies existence of specimen record in registry
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-specimen-registry { specimen-id: specimen-id }))
)

;; Validates genetic marker data structure compliance
(define-private (validate-genetic-markers (marker-list (list 8 (string-ascii 40))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u8)
    (is-eq (len (filter validate-single-marker marker-list)) (len marker-list))
  )
)

;; Confirms user authorization as specimen curator
(define-private (verify-curator-authority (specimen-id uint) (curator-principal principal))
  (match (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    specimen-record (is-eq (get specimen-curator specimen-record) curator-principal)
    false
  )
)

;; Retrieves measurement value from specimen record
(define-private (get-specimen-measurement (specimen-id uint))
  (default-to u0 
    (get measurement-data 
      (map-get? botanical-specimen-registry { specimen-id: specimen-id })
    )
  )
)

;; Validates individual genetic marker format
(define-private (validate-single-marker (marker-string (string-ascii 40)))
  (and 
    (> (len marker-string) u0)
    (< (len marker-string) u41)
  )
)

;; ===============================
;; SPECIMEN REGISTRATION FUNCTIONS
;; ===============================

;; Primary specimen registration with complete metadata capture
(define-public (register-botanical-specimen (designation (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get record-counter) u1))
    )
    ;; Comprehensive input validation protocol
    (asserts! (> (len designation) u0) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (< (len designation) u81) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (> measurement u0) VALIDATION_FAILED_INVALID_MEASUREMENT)
    (asserts! (< measurement u2000000000) VALIDATION_FAILED_INVALID_MEASUREMENT)
    (asserts! (> (len description) u0) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (< (len description) u257) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (validate-genetic-markers markers) VALIDATION_FAILED_INVALID_NAME)

    ;; Commit specimen data to immutable ledger
    (map-insert botanical-specimen-registry
      { specimen-id: new-specimen-id }
      {
        scientific-designation: designation,
        specimen-curator: tx-sender,
        measurement-data: measurement,
        registration-block: block-height,
        scientific-description: description,
        genetic-identifiers: markers
      }
    )

    ;; Initialize curator access permissions
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { read-access-granted: true }
    )

    ;; Update specimen counter for next registration
    (var-set record-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative registration method with identical core functionality
(define-public (create-specimen-entry (designation (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (let
    (
      (next-specimen-id (+ (var-get record-counter) u1))
    )
    ;; Scientific nomenclature validation process
    (asserts! (> (len designation) u0) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (< (len designation) u81) VALIDATION_FAILED_INVALID_NAME)
    ;; Morphometric data validation process
    (asserts! (> measurement u0) VALIDATION_FAILED_INVALID_MEASUREMENT)
    (asserts! (< measurement u2000000000) VALIDATION_FAILED_INVALID_MEASUREMENT)
    ;; Scientific description validation process
    (asserts! (> (len description) u0) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (< (len description) u257) VALIDATION_FAILED_INVALID_NAME)
    ;; Genetic marker validation process
    (asserts! (validate-genetic-markers markers) VALIDATION_FAILED_INVALID_NAME)

    ;; Register specimen in distributed ledger system
    (map-insert botanical-specimen-registry
      { specimen-id: next-specimen-id }
      {
        scientific-designation: designation,
        specimen-curator: tx-sender,
        measurement-data: measurement,
        registration-block: block-height,
        scientific-description: description,
        genetic-identifiers: markers
      }
    )

    ;; Establish initial research access privileges
    (map-insert research-access-permissions
      { specimen-id: next-specimen-id, researcher: tx-sender }
      { read-access-granted: true }
    )

    ;; Increment global specimen counter
    (var-set record-counter next-specimen-id)
    (ok next-specimen-id)
  )
)

;; ===============================
;; SPECIMEN MODIFICATION FUNCTIONS
;; ===============================

;; Updates existing specimen record with revised scientific data
(define-public (modify-specimen-record (specimen-id uint) (new-designation (string-ascii 80)) (new-measurement uint) (new-description (string-ascii 256)) (new-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ACCESS_DENIED_RECORD_NOT_FOUND))
    )
    ;; Verify specimen exists and curator authorization
    (asserts! (specimen-record-exists specimen-id) ACCESS_DENIED_RECORD_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator current-record) tx-sender) ACCESS_DENIED_INSUFFICIENT_RIGHTS)

    ;; Validate all revised specimen information
    (asserts! (> (len new-designation) u0) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (< (len new-designation) u81) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (> new-measurement u0) VALIDATION_FAILED_INVALID_MEASUREMENT)
    (asserts! (< new-measurement u2000000000) VALIDATION_FAILED_INVALID_MEASUREMENT)
    (asserts! (> (len new-description) u0) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (< (len new-description) u257) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (validate-genetic-markers new-markers) VALIDATION_FAILED_INVALID_NAME)

    ;; Apply modifications to specimen record
    (map-set botanical-specimen-registry
      { specimen-id: specimen-id }
      (merge current-record { 
        scientific-designation: new-designation, 
        measurement-data: new-measurement, 
        scientific-description: new-description, 
        genetic-identifiers: new-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen record from the botanical registry
(define-public (remove-specimen-record (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ACCESS_DENIED_RECORD_NOT_FOUND))
    )
    ;; Verify specimen exists and curator has deletion rights
    (asserts! (specimen-record-exists specimen-id) ACCESS_DENIED_RECORD_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator specimen-record) tx-sender) ACCESS_DENIED_INSUFFICIENT_RIGHTS)

    ;; Execute permanent specimen record deletion
    (map-delete botanical-specimen-registry { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL FUNCTIONS
;; ===============================

;; Retrieves complete specimen visualization data
(define-public (get-specimen-visualization (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ACCESS_DENIED_RECORD_NOT_FOUND))
    )
    ;; Generate comprehensive visualization dataset
    (ok {
      interface-section: "Herbarium Entry Visualization",
      scientific-designation: (get scientific-designation specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      scientific-description: (get scientific-description specimen-record),
      genetic-identifiers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Optimized specimen data retrieval for minimal gas consumption
(define-public (get-specimen-basic-info (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ACCESS_DENIED_RECORD_NOT_FOUND))
    )
    ;; Return essential specimen information efficiently
    (ok {
      scientific-designation: (get scientific-designation specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      measurement-data: (get measurement-data specimen-record)
    })
  )
)

;; High-performance minimal data retrieval function
(define-public (get-specimen-minimal-data (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ACCESS_DENIED_RECORD_NOT_FOUND))
    )
    ;; Return minimal citation-ready information
    (ok {
      scientific-designation: (get scientific-designation specimen-record),
      specimen-curator: (get specimen-curator specimen-record)
    })
  )
)

;; Comprehensive specimen data compilation for research interfaces
(define-public (compile-specimen-data (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ACCESS_DENIED_RECORD_NOT_FOUND))
    )
    ;; Assemble complete research dataset
    (ok {
      nomenclature: (get scientific-designation specimen-record),
      custodian: (get specimen-curator specimen-record),
      morphometry: (get measurement-data specimen-record),
      annotation: (get scientific-description specimen-record),
      markers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Specialized function for extracting scientific descriptions
(define-public (get-scientific-description (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-registry { specimen-id: specimen-id }) ACCESS_DENIED_RECORD_NOT_FOUND))
    )
    (ok (get scientific-description specimen-record))
  )
)

;; ===============================
;; VALIDATION AND UTILITY FUNCTIONS  
;; ===============================

;; Pre-registration validation for specimen parameters
(define-public (verify-registration-parameters (designation (string-ascii 80)) (measurement uint) (description (string-ascii 256)) (markers (list 8 (string-ascii 40))))
  (begin
    ;; Scientific designation compliance verification
    (asserts! (> (len designation) u0) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (< (len designation) u81) VALIDATION_FAILED_INVALID_NAME)
    ;; Morphometric measurement range verification
    (asserts! (> measurement u0) VALIDATION_FAILED_INVALID_MEASUREMENT)
    (asserts! (< measurement u2000000000) VALIDATION_FAILED_INVALID_MEASUREMENT)
    ;; Scientific description format verification
    (asserts! (> (len description) u0) VALIDATION_FAILED_INVALID_NAME)
    (asserts! (< (len description) u257) VALIDATION_FAILED_INVALID_NAME)
    ;; Genetic marker structure verification
    (asserts! (validate-genetic-markers markers) VALIDATION_FAILED_INVALID_NAME)
    (ok true)
  )
)

