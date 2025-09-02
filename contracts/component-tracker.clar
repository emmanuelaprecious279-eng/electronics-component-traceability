;; Electronics Component Traceability Smart Contract
;; A semiconductor and electronic parts tracking system with authenticity verification,
;; quality control, and warranty management for manufacturers.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-data (err u104))
(define-constant err-expired-warranty (err u105))

;; Data Variables
(define-data-var component-id-nonce uint u0)

;; Data Maps

;; Component registry with detailed tracking information
(define-map components
  { component-id: uint }
  {
    manufacturer: principal,
    part-number: (string-ascii 50),
    batch-number: (string-ascii 20),
    manufacturing-date: uint,
    component-type: (string-ascii 30),
    quality-grade: (string-ascii 10),
    warranty-period: uint,
    authenticity-verified: bool,
    current-owner: principal,
    status: (string-ascii 20)
  }
)

;; Quality control test results
(define-map quality-tests
  { component-id: uint, test-id: uint }
  {
    test-type: (string-ascii 30),
    test-result: (string-ascii 20),
    test-date: uint,
    tester: principal,
    test-data: (string-ascii 200)
  }
)

;; Ownership transfer history
(define-map ownership-history
  { component-id: uint, transfer-id: uint }
  {
    from-owner: principal,
    to-owner: principal,
    transfer-date: uint,
    transfer-reason: (string-ascii 100)
  }
)

;; Authorized manufacturers
(define-map authorized-manufacturers
  { manufacturer: principal }
  { authorized: bool, registration-date: uint }
)

;; Component counts per manufacturer
(define-map manufacturer-component-counts
  { manufacturer: principal }
  { count: uint }
)

;; Transfer counters for ownership history
(define-map component-transfer-counts
  { component-id: uint }
  { count: uint }
)

;; Test counters for quality tests
(define-map component-test-counts
  { component-id: uint }
  { count: uint }
)

;; Private Functions

;; Get next component ID
(define-private (get-next-component-id)
  (let ((current-id (var-get component-id-nonce)))
    (var-set component-id-nonce (+ current-id u1))
    current-id
  )
)

;; Check if warranty is still valid
(define-private (is-warranty-valid (component-id uint) (current-block uint))
  (match (map-get? components { component-id: component-id })
    component-data
    (let (
      (manufacturing-date (get manufacturing-date component-data))
      (warranty-period (get warranty-period component-data))
      (warranty-end (+ manufacturing-date warranty-period))
    )
      (<= current-block warranty-end)
    )
    false
  )
)

;; Public Functions

;; Register a new manufacturer (only contract owner)
(define-public (register-manufacturer (manufacturer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? authorized-manufacturers { manufacturer: manufacturer })) err-already-exists)
    (map-set authorized-manufacturers
      { manufacturer: manufacturer }
      { authorized: true, registration-date: stacks-block-height }
    )
    (ok true)
  )
)

;; Register a new component (only authorized manufacturers)
(define-public (register-component
  (part-number (string-ascii 50))
  (batch-number (string-ascii 20))
  (component-type (string-ascii 30))
  (quality-grade (string-ascii 10))
  (warranty-period uint)
)
  (let (
    (component-id (get-next-component-id))
    (manufacturer tx-sender)
  )
    ;; Check if manufacturer is authorized
    (match (map-get? authorized-manufacturers { manufacturer: manufacturer })
      auth-data
      (begin
        (asserts! (get authorized auth-data) err-unauthorized)
        ;; Register the component
        (map-set components
          { component-id: component-id }
          {
            manufacturer: manufacturer,
            part-number: part-number,
            batch-number: batch-number,
            manufacturing-date: stacks-block-height,
            component-type: component-type,
            quality-grade: quality-grade,
            warranty-period: warranty-period,
            authenticity-verified: true,
            current-owner: manufacturer,
            status: "manufactured"
          }
        )
        ;; Update manufacturer component count
        (let (
          (current-count (default-to u0 (get count (map-get? manufacturer-component-counts { manufacturer: manufacturer }))))
        )
          (map-set manufacturer-component-counts
            { manufacturer: manufacturer }
            { count: (+ current-count u1) }
          )
        )
        (ok component-id)
      )
      err-unauthorized
    )
  )
)

;; Record quality test results (only component owner or manufacturer)
(define-public (record-quality-test
  (component-id uint)
  (test-type (string-ascii 30))
  (test-result (string-ascii 20))
  (test-data (string-ascii 200))
)
  (match (map-get? components { component-id: component-id })
    component-data
    (begin
      ;; Check authorization (owner or manufacturer)
      (asserts! (or 
        (is-eq tx-sender (get current-owner component-data))
        (is-eq tx-sender (get manufacturer component-data))
      ) err-unauthorized)
      
      (let (
        (test-count (default-to u0 (get count (map-get? component-test-counts { component-id: component-id }))))
        (test-id test-count)
      )
        ;; Record the test
        (map-set quality-tests
          { component-id: component-id, test-id: test-id }
          {
            test-type: test-type,
            test-result: test-result,
            test-date: stacks-block-height,
            tester: tx-sender,
            test-data: test-data
          }
        )
        ;; Update test counter
        (map-set component-test-counts
          { component-id: component-id }
          { count: (+ test-count u1) }
        )
        (ok test-id)
      )
    )
    err-not-found
  )
)

;; Transfer component ownership
(define-public (transfer-ownership (component-id uint) (new-owner principal) (reason (string-ascii 100)))
  (match (map-get? components { component-id: component-id })
    component-data
    (begin
      ;; Check if caller is current owner
      (asserts! (is-eq tx-sender (get current-owner component-data)) err-unauthorized)
      
      (let (
        (transfer-count (default-to u0 (get count (map-get? component-transfer-counts { component-id: component-id }))))
        (transfer-id transfer-count)
      )
        ;; Record ownership transfer
        (map-set ownership-history
          { component-id: component-id, transfer-id: transfer-id }
          {
            from-owner: tx-sender,
            to-owner: new-owner,
            transfer-date: stacks-block-height,
            transfer-reason: reason
          }
        )
        ;; Update component owner
        (map-set components
          { component-id: component-id }
          (merge component-data { current-owner: new-owner, status: "transferred" })
        )
        ;; Update transfer counter
        (map-set component-transfer-counts
          { component-id: component-id }
          { count: (+ transfer-count u1) }
        )
        (ok transfer-id)
      )
    )
    err-not-found
  )
)

;; Update component status (only current owner)
(define-public (update-component-status (component-id uint) (new-status (string-ascii 20)))
  (match (map-get? components { component-id: component-id })
    component-data
    (begin
      (asserts! (is-eq tx-sender (get current-owner component-data)) err-unauthorized)
      (map-set components
        { component-id: component-id }
        (merge component-data { status: new-status })
      )
      (ok true)
    )
    err-not-found
  )
)

;; Read-only Functions

;; Get component information
(define-read-only (get-component (component-id uint))
  (map-get? components { component-id: component-id })
)

;; Get quality test results
(define-read-only (get-quality-test (component-id uint) (test-id uint))
  (map-get? quality-tests { component-id: component-id, test-id: test-id })
)

;; Get ownership transfer record
(define-read-only (get-ownership-transfer (component-id uint) (transfer-id uint))
  (map-get? ownership-history { component-id: component-id, transfer-id: transfer-id })
)

;; Check if manufacturer is authorized
(define-read-only (is-manufacturer-authorized (manufacturer principal))
  (default-to false (get authorized (map-get? authorized-manufacturers { manufacturer: manufacturer })))
)

;; Get manufacturer component count
(define-read-only (get-manufacturer-component-count (manufacturer principal))
  (default-to u0 (get count (map-get? manufacturer-component-counts { manufacturer: manufacturer })))
)

;; Check warranty status
(define-read-only (check-warranty-status (component-id uint))
  (let ((is-valid (is-warranty-valid component-id stacks-block-height)))
    (ok { warranty-valid: is-valid, current-block: stacks-block-height })
  )
)

;; Verify component authenticity
(define-read-only (verify-authenticity (component-id uint))
  (match (map-get? components { component-id: component-id })
    component-data
    (ok {
      authentic: (get authenticity-verified component-data),
      manufacturer: (get manufacturer component-data),
      manufacturing-date: (get manufacturing-date component-data)
    })
    err-not-found
  )
)
