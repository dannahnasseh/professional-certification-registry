;; Professional Certification Registry
;; A smart contract for tracking professional licenses, course completions, and renewal management

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ALREADY-EXISTS (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-EXPIRED (err u103))
(define-constant ERR-INVALID-RENEWAL (err u104))
(define-constant ERR-INVALID-COURSE (err u105))

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Data structures
(define-map certifications
  { professional: principal, cert-id: uint }
  {
    cert-type: (string-ascii 50),
    issue-date: uint,
    expiry-date: uint,
    renewal-required: bool,
    status: (string-ascii 20),
    issuing-authority: (string-ascii 100)
  }
)

(define-map courses
  uint
  {
    title: (string-ascii 100),
    provider: (string-ascii 100),
    credit-hours: uint,
    category: (string-ascii 50),
    is-active: bool
  }
)

(define-map course-completions
  { professional: principal, course-id: uint }
  {
    completion-date: uint,
    grade: (string-ascii 10),
    credits-earned: uint,
    certificate-hash: (buff 32)
  }
)

(define-map professional-profiles
  principal
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    profession: (string-ascii 50),
    total-credits: uint,
    last-renewal: uint
  }
)

;; Data variables for ID tracking
(define-data-var next-cert-id uint u1)
(define-data-var next-course-id uint u1)

;; Authorization check
(define-private (is-owner)
  (is-eq tx-sender (var-get contract-owner))
)

;; Register a new professional
(define-public (register-professional (name (string-ascii 100)) (license-number (string-ascii 50)) (profession (string-ascii 50)))
  (let ((professional tx-sender))
    (asserts! (is-none (map-get? professional-profiles professional)) ERR-ALREADY-EXISTS)
    (map-set professional-profiles professional {
      name: name,
      license-number: license-number,
      profession: profession,
      total-credits: u0,
      last-renewal: u0
    })
    (ok true)
  )
)

;; Issue a new certification
(define-public (issue-certification 
  (professional principal) 
  (cert-type (string-ascii 50))
  (expiry-date uint)
  (issuing-authority (string-ascii 100))
)
  (let ((cert-id (var-get next-cert-id)))
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? professional-profiles professional)) ERR-NOT-FOUND)
    (map-set certifications { professional: professional, cert-id: cert-id } {
      cert-type: cert-type,
      issue-date: stacks-block-height,
      expiry-date: expiry-date,
      renewal-required: true,
      status: "active",
      issuing-authority: issuing-authority
    })
    (var-set next-cert-id (+ cert-id u1))
    (ok cert-id)
  )
)

;; Add a new course to the registry
(define-public (add-course 
  (title (string-ascii 100))
  (provider (string-ascii 100))
  (credit-hours uint)
  (category (string-ascii 50))
)
  (let ((course-id (var-get next-course-id)))
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (map-set courses course-id {
      title: title,
      provider: provider,
      credit-hours: credit-hours,
      category: category,
      is-active: true
    })
    (var-set next-course-id (+ course-id u1))
    (ok course-id)
  )
)

;; Record course completion
(define-public (complete-course 
  (course-id uint)
  (grade (string-ascii 10))
  (certificate-hash (buff 32))
)
  (let 
    (
      (professional tx-sender)
      (course-data (unwrap! (map-get? courses course-id) ERR-NOT-FOUND))
      (profile-data (unwrap! (map-get? professional-profiles professional) ERR-NOT-FOUND))
    )
    (asserts! (get is-active course-data) ERR-INVALID-COURSE)
    (asserts! (is-none (map-get? course-completions { professional: professional, course-id: course-id })) ERR-ALREADY-EXISTS)
    
    ;; Record completion
    (map-set course-completions { professional: professional, course-id: course-id } {
      completion-date: stacks-block-height,
      grade: grade,
      credits-earned: (get credit-hours course-data),
      certificate-hash: certificate-hash
    })
    
    ;; Update professional's total credits
    (map-set professional-profiles professional
      (merge profile-data { total-credits: (+ (get total-credits profile-data) (get credit-hours course-data)) })
    )
    (ok true)
  )
)

;; Renew certification
(define-public (renew-certification (cert-id uint) (new-expiry-date uint))
  (let 
    (
      (professional tx-sender)
      (cert-key { professional: professional, cert-id: cert-id })
      (cert-data (unwrap! (map-get? certifications cert-key) ERR-NOT-FOUND))
    )
    (asserts! (< stacks-block-height (get expiry-date cert-data)) ERR-EXPIRED)
    (asserts! (get renewal-required cert-data) ERR-INVALID-RENEWAL)
    
    (map-set certifications cert-key
      (merge cert-data { 
        expiry-date: new-expiry-date,
        status: "active"
      })
    )
    
    ;; Update professional's last renewal
    (let ((profile-data (unwrap! (map-get? professional-profiles professional) ERR-NOT-FOUND)))
      (map-set professional-profiles professional
        (merge profile-data { last-renewal: stacks-block-height })
      )
    )
    (ok true)
  )
)

;; Update certification status (admin only)
(define-public (update-certification-status (professional principal) (cert-id uint) (new-status (string-ascii 20)))
  (let ((cert-key { professional: professional, cert-id: cert-id }))
    (asserts! (is-owner) ERR-NOT-AUTHORIZED)
    (let ((cert-data (unwrap! (map-get? certifications cert-key) ERR-NOT-FOUND)))
      (map-set certifications cert-key
        (merge cert-data { status: new-status })
      )
      (ok true)
    )
  )
)

;; Read-only functions

;; Get professional profile
(define-read-only (get-professional-profile (professional principal))
  (map-get? professional-profiles professional)
)

;; Get certification details
(define-read-only (get-certification (professional principal) (cert-id uint))
  (map-get? certifications { professional: professional, cert-id: cert-id })
)

;; Get course details
(define-read-only (get-course (course-id uint))
  (map-get? courses course-id)
)

;; Get course completion
(define-read-only (get-course-completion (professional principal) (course-id uint))
  (map-get? course-completions { professional: professional, course-id: course-id })
)

;; Check if certification is expired
(define-read-only (is-certification-expired (professional principal) (cert-id uint))
  (match (map-get? certifications { professional: professional, cert-id: cert-id })
    cert-data (> stacks-block-height (get expiry-date cert-data))
    true
  )
)

;; Get renewal reminder (checks if certification expires within 30 blocks)
(define-read-only (get-renewal-reminder (professional principal) (cert-id uint))
  (match (map-get? certifications { professional: professional, cert-id: cert-id })
    cert-data 
      (and 
        (get renewal-required cert-data)
        (< (- (get expiry-date cert-data) stacks-block-height) u30)
        (> (get expiry-date cert-data) stacks-block-height)
      )
    false
  )
)

;; Get contract owner
(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Get next certification ID
(define-read-only (get-next-cert-id)
  (var-get next-cert-id)
)

;; Get next course ID
(define-read-only (get-next-course-id)
  (var-get next-course-id)
)
