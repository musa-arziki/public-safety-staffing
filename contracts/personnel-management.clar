(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-status (err u103))

(define-map candidates
  { candidate-id: uint }
  {
    name: (string-ascii 100),
    campaign-source: (string-ascii 100),
    testing-status: (string-ascii 50),
    background-check-status: (string-ascii 50),
    academy-placement: (optional (string-ascii 100)),
    active: bool,
    created-at: uint
  }
)

(define-map recruitment-campaigns
  { campaign-id: uint }
  {
    name: (string-ascii 100),
    position-type: (string-ascii 50),
    start-date: uint,
    end-date: uint,
    target-hires: uint,
    active: bool
  }
)

(define-map testing-schedules
  { candidate-id: uint }
  {
    test-date: uint,
    test-type: (string-ascii 50),
    location: (string-ascii 100),
    result: (optional (string-ascii 20))
  }
)

(define-data-var candidate-nonce uint u0)
(define-data-var campaign-nonce uint u0)

(define-public (create-campaign (name (string-ascii 100)) (position-type (string-ascii 50)) (start-date uint) (end-date uint) (target-hires uint))
  (let ((campaign-id (+ (var-get campaign-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set recruitment-campaigns
      { campaign-id: campaign-id }
      {
        name: name,
        position-type: position-type,
        start-date: start-date,
        end-date: end-date,
        target-hires: target-hires,
        active: true
      }
    )
    (var-set campaign-nonce campaign-id)
    (ok campaign-id)
  )
)

(define-public (register-candidate (name (string-ascii 100)) (campaign-source (string-ascii 100)))
  (let ((candidate-id (+ (var-get candidate-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set candidates
      { candidate-id: candidate-id }
      {
        name: name,
        campaign-source: campaign-source,
        testing-status: "not-scheduled",
        background-check-status: "pending",
        academy-placement: none,
        active: true,
        created-at: stacks-block-height
      }
    )
    (var-set candidate-nonce candidate-id)
    (ok candidate-id)
  )
)

(define-public (schedule-testing (candidate-id uint) (test-date uint) (test-type (string-ascii 50)) (location (string-ascii 100)))
  (let ((candidate (unwrap! (map-get? candidates { candidate-id: candidate-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set testing-schedules
      { candidate-id: candidate-id }
      {
        test-date: test-date,
        test-type: test-type,
        location: location,
        result: none
      }
    )
    (ok (map-set candidates
      { candidate-id: candidate-id }
      (merge candidate { testing-status: "scheduled" })
    ))
  )
)

(define-public (update-test-result (candidate-id uint) (result (string-ascii 20)))
  (let 
    (
      (candidate (unwrap! (map-get? candidates { candidate-id: candidate-id }) err-not-found))
      (test-schedule (unwrap! (map-get? testing-schedules { candidate-id: candidate-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set testing-schedules
      { candidate-id: candidate-id }
      (merge test-schedule { result: (some result) })
    )
    (ok (map-set candidates
      { candidate-id: candidate-id }
      (merge candidate { testing-status: "completed" })
    ))
  )
)

(define-public (update-background-status (candidate-id uint) (status (string-ascii 50)))
  (let ((candidate (unwrap! (map-get? candidates { candidate-id: candidate-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set candidates
      { candidate-id: candidate-id }
      (merge candidate { background-check-status: status })
    ))
  )
)

(define-public (assign-academy-placement (candidate-id uint) (academy (string-ascii 100)))
  (let ((candidate (unwrap! (map-get? candidates { candidate-id: candidate-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set candidates
      { candidate-id: candidate-id }
      (merge candidate { academy-placement: (some academy) })
    ))
  )
)

(define-read-only (get-candidate (candidate-id uint))
  (ok (map-get? candidates { candidate-id: candidate-id }))
)

(define-read-only (get-campaign (campaign-id uint))
  (ok (map-get? recruitment-campaigns { campaign-id: campaign-id }))
)

(define-read-only (get-testing-schedule (candidate-id uint))
  (ok (map-get? testing-schedules { candidate-id: candidate-id }))
)

(define-read-only (get-candidate-count)
  (ok (var-get candidate-nonce))
)

(define-read-only (get-campaign-count)
  (ok (var-get campaign-nonce))
)
