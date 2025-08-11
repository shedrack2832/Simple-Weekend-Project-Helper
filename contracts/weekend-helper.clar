;; contracts/helper-requests.clar
;; Simple Weekend Project Helper - Core functionality for help requests and tool lending

;; Data structures
(define-map helper-requests
  { request-id: uint }
  {
    requester: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    status: (string-ascii 20),
    helper: (optional principal),
    created-at: uint
  }
)

(define-map tools
  { tool-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    description: (string-ascii 200),
    available: bool,
    borrower: (optional principal)
  }
)

(define-map project-progress
  { request-id: uint }
  {
    progress-percentage: uint,
    last-updated: uint,
    notes: (string-ascii 300)
  }
)

;; Data vars
(define-data-var next-request-id uint u1)
(define-data-var next-tool-id uint u1)

;; Constants
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-TAKEN (err u409))

;; Helper request functions
(define-public (create-help-request (title (string-ascii 100)) (description (string-ascii 500)))
  (let ((request-id (var-get next-request-id)))
    (map-set helper-requests
      { request-id: request-id }
      {
        requester: tx-sender,
        title: title,
        description: description,
        status: "open",
        helper: none,
        created-at: stacks-block-height
      }
    )
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

(define-public (accept-help-request (request-id uint))
  (match (map-get? helper-requests { request-id: request-id })
    request (if (is-eq (get status request) "open")
              (begin
                (map-set helper-requests
                  { request-id: request-id }
                  (merge request { status: "in-progress", helper: (some tx-sender) })
                )
                (ok true)
              )
              ERR-ALREADY-TAKEN
            )
    ERR-NOT-FOUND
  )
)

(define-public (complete-help-request (request-id uint))
  (match (map-get? helper-requests { request-id: request-id })
    request (if (is-eq (get helper request) (some tx-sender))
              (begin
                (map-set helper-requests
                  { request-id: request-id }
                  (merge request { status: "completed" })
                )
                (ok true)
              )
              ERR-UNAUTHORIZED
            )
    ERR-NOT-FOUND
  )
)

;; Tool lending functions
(define-public (add-tool (name (string-ascii 50)) (description (string-ascii 200)))
  (let ((tool-id (var-get next-tool-id)))
    (map-set tools
      { tool-id: tool-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        available: true,
        borrower: none
      }
    )
    (var-set next-tool-id (+ tool-id u1))
    (ok tool-id)
  )
)

(define-public (borrow-tool (tool-id uint))
  (match (map-get? tools { tool-id: tool-id })
    tool (if (get available tool)
           (begin
             (map-set tools
               { tool-id: tool-id }
               (merge tool { available: false, borrower: (some tx-sender) })
             )
             (ok true)
           )
           ERR-ALREADY-TAKEN
         )
    ERR-NOT-FOUND
  )
)

(define-public (return-tool (tool-id uint))
  (match (map-get? tools { tool-id: tool-id })
    tool (if (is-eq (get borrower tool) (some tx-sender))
           (begin
             (map-set tools
               { tool-id: tool-id }
               (merge tool { available: true, borrower: none })
             )
             (ok true)
           )
           ERR-UNAUTHORIZED
         )
    ERR-NOT-FOUND
  )
)

;; Progress tracking functions
(define-public (update-progress (request-id uint) (progress uint) (notes (string-ascii 300)))
  (match (map-get? helper-requests { request-id: request-id })
    request (if (is-eq (get helper request) (some tx-sender))
              (begin
                (map-set project-progress
                  { request-id: request-id }
                  {
                    progress-percentage: progress,
                    last-updated: stacks-block-height,
                    notes: notes
                  }
                )
                (ok true)
              )
              ERR-UNAUTHORIZED
            )
    ERR-NOT-FOUND
  )
)

;; Read-only functions
(define-read-only (get-help-request (request-id uint))
  (map-get? helper-requests { request-id: request-id })
)

(define-read-only (get-tool (tool-id uint))
  (map-get? tools { tool-id: tool-id })
)

(define-read-only (get-progress (request-id uint))
  (map-get? project-progress { request-id: request-id })
)

(define-read-only (get-next-request-id)
  (var-get next-request-id)
)

(define-read-only (get-next-tool-id)
  (var-get next-tool-id)
)
