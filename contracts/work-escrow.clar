;; work escrow Contract
;; Production-ready blockchain solution

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u8001))
(define-constant ERR_NOT_FOUND (err u8002))
(define-constant ERR_INVALID_PARAMETERS (err u8003))
(define-constant ERR_ALREADY_EXISTS (err u8004))

;; Data Variables
(define-data-var counter uint u0)
(define-data-var total-value uint u0)

;; Main data structure
(define-map records
  { id: uint }
  {
    owner: principal,
    data: (string-ascii 256),
    value: uint,
    timestamp: uint,
    status: uint
  }
)

;; User tracking
(define-map user-records
  { user: principal }
  { record-ids: (list 50 uint), total: uint }
)

;; Read-only functions
(define-read-only (get-record (id uint))
  (map-get? records { id: id })
)

(define-read-only (get-user-records (user principal))
  (default-to { record-ids: (list), total: u0 }
    (map-get? user-records { user: user })
  )
)

;; Public functions
(define-public (create-record (data (string-ascii 256)) (value uint))
  (let ((id (+ (var-get counter) u1)))
    (asserts! (> value u0) ERR_INVALID_PARAMETERS)
    (asserts! (> (len data) u0) ERR_INVALID_PARAMETERS)
    
    (map-set records
      { id: id }
      {
        owner: tx-sender,
        data: data,
        value: value,
        timestamp: burn-block-height,
        status: u1
      }
    )
    
    (var-set counter id)
    (var-set total-value (+ (var-get total-value) value))
    (ok id)
  )
)

(define-public (update-record (id uint) (new-data (string-ascii 256)))
  (let ((record-data (unwrap! (get-record id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner record-data)) ERR_NOT_AUTHORIZED)
    
    (map-set records
      { id: id }
      (merge record-data { data: new-data })
    )
    (ok id)
  )
)

(define-public (transfer-record (id uint) (new-owner principal))
  (let ((record-data (unwrap! (get-record id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner record-data)) ERR_NOT_AUTHORIZED)
    
    (map-set records
      { id: id }
      (merge record-data { owner: new-owner })
    )
    (ok id)
  )
)
