(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_CERTIFICATE_EXISTS (err u201))
(define-constant ERR_CERTIFICATE_NOT_FOUND (err u202))
(define-constant ERR_INVALID_CERTIFICATE (err u203))

(define-data-var next-certificate-id uint u1)

(define-map authorized-issuers
  { issuer: principal }
  { institution-name: (string-ascii 50), verified: bool }
)

(define-map certificates
  { certificate-id: uint }
  {
    student: principal,
    issuer: principal,
    achievement-title: (string-ascii 100),
    course-code: (string-ascii 20),
    completion-date: uint,
    grade-score: uint,
    metadata-hash: (string-ascii 64),
    issued-block: uint,
    verified: bool
  }
)

(define-map student-certificates
  { student: principal, certificate-id: uint }
  { earned: bool }
)

(define-map issuer-stats
  { issuer: principal }
  { total-issued: uint, total-verified: uint }
)

(define-public (register-issuer (issuer principal) (institution-name (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set authorized-issuers
      { issuer: issuer }
      { institution-name: institution-name, verified: true }
    )
    (ok true)
  )
)

(define-public (issue-certificate
  (student principal)
  (achievement-title (string-ascii 100))
  (course-code (string-ascii 20))
  (grade-score uint)
  (metadata-hash (string-ascii 64))
)
  (let
    (
      (certificate-id (var-get next-certificate-id))
      (issuer-info (map-get? authorized-issuers { issuer: tx-sender }))
    )
    (asserts! (is-some issuer-info) ERR_NOT_AUTHORIZED)
    (asserts! (> (len achievement-title) u0) ERR_INVALID_CERTIFICATE)
    (asserts! (<= grade-score u100) ERR_INVALID_CERTIFICATE)
    
    (map-set certificates
      { certificate-id: certificate-id }
      {
        student: student,
        issuer: tx-sender,
        achievement-title: achievement-title,
        course-code: course-code,
        completion-date: stacks-block-height,
        grade-score: grade-score,
        metadata-hash: metadata-hash,
        issued-block: stacks-block-height,
        verified: true
      }
    )
    
    (map-set student-certificates
      { student: student, certificate-id: certificate-id }
      { earned: true }
    )
    
    (let
      (
        (current-stats (default-to 
          { total-issued: u0, total-verified: u0 }
          (map-get? issuer-stats { issuer: tx-sender })
        ))
      )
      (map-set issuer-stats
        { issuer: tx-sender }
        {
          total-issued: (+ (get total-issued current-stats) u1),
          total-verified: (+ (get total-verified current-stats) u1)
        }
      )
    )
    
    (var-set next-certificate-id (+ certificate-id u1))
    (ok certificate-id)
  )
)

(define-read-only (get-certificate (certificate-id uint))
  (map-get? certificates { certificate-id: certificate-id })
)

(define-read-only (verify-certificate (certificate-id uint))
  (match (map-get? certificates { certificate-id: certificate-id })
    cert (get verified cert)
    false
  )
)

(define-read-only (has-certificate (student principal) (certificate-id uint))
  (is-some (map-get? student-certificates { student: student, certificate-id: certificate-id }))
)

(define-read-only (get-issuer-info (issuer principal))
  (map-get? authorized-issuers { issuer: issuer })
)

(define-read-only (get-issuer-stats (issuer principal))
  (map-get? issuer-stats { issuer: issuer })
)
