;; JobChain - Reputation-based Blockchain Job Board
;; Single-contract MVP implementing job posting, applications, hiring,
;; completion, payment approval (non-escrow), and mutual reputation.
;; No cross-contract calls, no traits. Uses native STX transfers only.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant VERSION u1)

;; job statuses
(define-constant STATUS-OPEN u0)
(define-constant STATUS-ASSIGNED u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-CANCELED u3)

;; application statuses
(define-constant APP-APPLIED u0)
(define-constant APP-WITHDRAWN u1)
(define-constant APP-HIRED u2)
(define-constant APP-REJECTED u3)

;; error codes
(define-constant E-NOT-FOUND u100)
(define-constant E-UNAUTHORIZED u101)
(define-constant E-INVALID u102)
(define-constant E-NOT-OPEN u103)
(define-constant E-ALREADY-APPLIED u104)
(define-constant E-ALREADY-ASSIGNED u105)
(define-constant E-NOT-ASSIGNED u106)
(define-constant E-NOT-EMPLOYER u107)
(define-constant E-ALREADY-PAID u108)
(define-constant E-NO-WORKER u109)
(define-constant E-ALREADY-RATED u110)
(define-constant E-BAD-RATING u111)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Vars
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-data-var next-job-id uint u1)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data Maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-map jobs
  (tuple (id uint))
  (tuple
    (employer principal)
    (title (buff 64))
    (desc (buff 256))
    (reward uint)
    (status uint)
    (worker (optional principal))
    (applicants uint)
    (created-at uint)
    (deadline (optional uint))
    (paid bool)
    (disputed bool)
  )
)

(define-map applications
  (tuple
    (job-id uint)
    (applicant principal)
  )
  (tuple
    (note (buff 128))
    (status uint)
    (applied-at uint)
  )
)

(define-map reputation
  (tuple (who principal))
  (tuple
    (employer-score uint)
    (worker-score uint)
    (completed uint)
    (disputes uint)
    (ratings uint)
  )
)

(define-map ratings
  (tuple
    (job-id uint)
    (rater principal)
  )
  (tuple
    (rated bool)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ZERO-REP
  { employer-score: u0, worker-score: u0, completed: u0, disputes: u0, ratings: u0 })

(define-read-only (get-version)
  VERSION)

(define-read-only (get-next-job-id)
  (var-get next-job-id))

(define-read-only (get-job (job-id uint))
  (map-get? jobs { id: job-id }))

(define-read-only (get-application (job-id uint) (who principal))
  (map-get? applications { job-id: job-id, applicant: who }))

(define-read-only (get-reputation (who principal))
  (default-to ZERO-REP (map-get? reputation { who: who })))

(define-read-only (has-applied (job-id uint) (who principal))
  (is-some (map-get? applications { job-id: job-id, applicant: who })))

(define-read-only (job-owner (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (ok (get employer j))
    (err E-NOT-FOUND)))

(define-read-only (job-status (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (ok (get status j))
    (err E-NOT-FOUND)))

(define-read-only (job-reward (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (ok (get reward j))
    (err E-NOT-FOUND)))

(define-read-only (is-paid (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (ok (get paid j))
    (err E-NOT-FOUND)))

(define-read-only (assigned-worker (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (ok (get worker j))
    (err E-NOT-FOUND)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private utility functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (ensure-employer (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (if (is-eq (get employer j) tx-sender)
          (ok j)
          (err E-UNAUTHORIZED))
    (err E-NOT-FOUND)))

(define-private (ensure-worker (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (match (get worker j)
        w (if (is-eq w tx-sender)
               (ok j)
               (err E-UNAUTHORIZED))
        (err E-NO-WORKER))
    (err E-NOT-FOUND)))

(define-private (update-rep-on-complete (employer principal) (worker principal))
  (let
    (
      (er (default-to ZERO-REP (map-get? reputation { who: employer })))
      (wr (default-to ZERO-REP (map-get? reputation { who: worker })))
      (new-er { employer-score: (+ (get employer-score er) u1)
                , worker-score: (get worker-score er)
                , completed: (+ (get completed er) u1)
                , disputes: (get disputes er)
                , ratings: (get ratings er) })
      (new-wr { employer-score: (get employer-score wr)
                , worker-score: (+ (get worker-score wr) u1)
                , completed: (+ (get completed wr) u1)
                , disputes: (get disputes wr)
                , ratings: (get ratings wr) })
    )
    (begin
      (map-set reputation { who: employer } new-er)
      (map-set reputation { who: worker } new-wr)
      (ok true)
    )
  )
)

(define-private (bump-dispute (who principal))
  (let
    ((rep (default-to ZERO-REP (map-get? reputation { who: who }))))
    (map-set reputation { who: who }
      { employer-score: (get employer-score rep)
        , worker-score: (get worker-score rep)
        , completed: (get completed rep)
        , disputes: (+ (get disputes rep) u1)
        , ratings: (get ratings rep) })
  )
)

(define-private (record-rating (job-id uint) (rater principal))
  (if (is-some (map-get? ratings { job-id: job-id, rater: rater }))
      (err E-ALREADY-RATED)
      (begin
        (map-insert ratings { job-id: job-id, rater: rater } { rated: true })
        (ok true))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public entrypoints
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (create-job (title (buff 64)) (desc (buff 256)) (reward uint) (deadline (optional uint)))
  (if (<= reward u0)
      (err E-INVALID)
      (let
        (
          (id (var-get next-job-id))
        )
        (begin
          (map-insert jobs { id: id }
            {
              employer: tx-sender,
              title: title,
              desc: desc,
              reward: reward,
              status: STATUS-OPEN,
              worker: none,
              applicants: u0,
              created-at: u0,
              deadline: deadline,
              paid: false,
              disputed: false
            }
          )
          (var-set next-job-id (+ id u1))
          (ok id)
        )
      )
  )
)

(define-public (update-job (job-id uint) (title (buff 64)) (desc (buff 256)) (reward uint) (deadline (optional uint)))
  (if (<= reward u0)
      (err E-INVALID)
      (match (ensure-employer job-id)
        j (if (is-eq (get status j) STATUS-OPEN)
               (begin
                 (map-set jobs { id: job-id }
                   { employer: (get employer j)
                     , title: title
                     , desc: desc
                     , reward: reward
                     , status: (get status j)
                     , worker: (get worker j)
                     , applicants: (get applicants j)
                     , created-at: (get created-at j)
                     , deadline: deadline
                     , paid: (get paid j)
                     , disputed: (get disputed j) })
                 (ok true))
               (err E-NOT-OPEN))
        err-val (err err-val)))
)

(define-public (cancel-job (job-id uint))
  (match (ensure-employer job-id)
    j (if (or (is-eq (get status j) STATUS-OPEN)
              (is-eq (get status j) STATUS-ASSIGNED))
           (begin
             (map-set jobs { id: job-id }
               { employer: (get employer j)
                 , title: (get title j)
                 , desc: (get desc j)
                 , reward: (get reward j)
                 , status: STATUS-CANCELED
                 , worker: (get worker j)
                 , applicants: (get applicants j)
                 , created-at: (get created-at j)
                 , deadline: (get deadline j)
                 , paid: (get paid j)
                 , disputed: (get disputed j) })
             (ok true))
           (err E-INVALID))
    err-val (err err-val))
)

(define-public (apply (job-id uint) (note (buff 128)))
  (match (map-get? jobs { id: job-id })
    j (if (is-eq (get status j) STATUS-OPEN)
           (if (is-eq (get employer j) tx-sender)
               (err E-UNAUTHORIZED)
               (if (is-some (map-get? applications { job-id: job-id, applicant: tx-sender }))
                   (err E-ALREADY-APPLIED)
                   (begin
                     (map-insert applications { job-id: job-id, applicant: tx-sender }
                       { note: note, status: APP-APPLIED, applied-at: u0 })
                     (map-set jobs { id: job-id }
                       { employer: (get employer j)
                         , title: (get title j)
                         , desc: (get desc j)
                         , reward: (get reward j)
                         , status: (get status j)
                         , worker: (get worker j)
                         , applicants: (+ (get applicants j) u1)
                         , created-at: (get created-at j)
                         , deadline: (get deadline j)
                         , paid: (get paid j)
                         , disputed: (get disputed j) })
                     (ok true))))
           (err E-NOT-OPEN))
    (err E-NOT-FOUND))
)

(define-public (withdraw-application (job-id uint))
  (match (map-get? applications { job-id: job-id, applicant: tx-sender })
    a (if (is-eq (get status a) APP-APPLIED)
           (begin
             (map-set applications { job-id: job-id, applicant: tx-sender }
               { note: (get note a), status: APP-WITHDRAWN, applied-at: (get applied-at a) })
             (ok true))
           (err E-INVALID))
    (err E-NOT-FOUND))
)

(define-public (hire (job-id uint) (applicant principal))
  (match (ensure-employer job-id)
    j (if (is-eq (get status j) STATUS-OPEN)
           (match (map-get? applications { job-id: job-id, applicant: applicant })
             a (if (is-eq (get status a) APP-APPLIED)
                    (begin
                      (map-set jobs { id: job-id }
                        { employer: (get employer j)
                          , title: (get title j)
                          , desc: (get desc j)
                          , reward: (get reward j)
                          , status: STATUS-ASSIGNED
                          , worker: (some applicant)
                          , applicants: (get applicants j)
                          , created-at: (get created-at j)
                          , deadline: (get deadline j)
                          , paid: (get paid j)
                          , disputed: (get disputed j) })
                      (map-set applications { job-id: job-id, applicant: applicant }
                        { note: (get note a), status: APP-HIRED, applied-at: (get applied-at a) })
                      (ok true))
                    (err E-INVALID))
             (err E-NOT-FOUND))
           (err E-ALREADY-ASSIGNED))
    err-val (err err-val))
)

(define-public (submit-completion (job-id uint))
  (match (ensure-worker job-id)
    j (if (is-eq (get status j) STATUS-ASSIGNED)
           (begin
             (map-set jobs { id: job-id }
               { employer: (get employer j)
                 , title: (get title j)
                 , desc: (get desc j)
                 , reward: (get reward j)
                 , status: STATUS-COMPLETED
                 , worker: (get worker j)
                 , applicants: (get applicants j)
                 , created-at: (get created-at j)
                 , deadline: (get deadline j)
                 , paid: (get paid j)
                 , disputed: (get disputed j) })
             (ok true))
           (err E-INVALID))
    err-val (err err-val))
)

;; Payment is approved by the employer. This transfers STX from employer (tx-sender)
;; to the hired worker. No escrow in this MVP.
(define-public (approve-payment (job-id uint))
  (match (ensure-employer job-id)
    j (if (and (is-eq (get status j) STATUS-COMPLETED)
               (is-eq (get paid j) false))
           (match (get worker j)
             w (let ((amount (get reward j)))
                  (match (stx-transfer? amount tx-sender w)
                    okv (begin
                          (map-set jobs { id: job-id }
                            { employer: (get employer j)
                              , title: (get title j)
                              , desc: (get desc j)
                              , reward: (get reward j)
                              , status: (get status j)
                              , worker: (some w)
                              , applicants: (get applicants j)
                              , created-at: (get created-at j)
                              , deadline: (get deadline j)
                              , paid: true
                              , disputed: (get disputed j) })
                          (unwrap! (update-rep-on-complete (get employer j) w) (err E-INVALID))
                          (ok true))
                    errc (err errc)))
             (err E-NO-WORKER))
           (err E-ALREADY-PAID))
    err-val (err err-val))
)

(define-public (dispute (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (let ((is-party (or (is-eq (get employer j) tx-sender)
                          (match (get worker j) w (is-eq w tx-sender) false))))
         (if (not is-party)
             (err E-UNAUTHORIZED)
             (begin
               (map-set jobs { id: job-id }
                 { employer: (get employer j)
                   , title: (get title j)
                   , desc: (get desc j)
                   , reward: (get reward j)
                   , status: (get status j)
                   , worker: (get worker j)
                   , applicants: (get applicants j)
                   , created-at: (get created-at j)
                   , deadline: (get deadline j)
                   , paid: (get paid j)
                   , disputed: true })
               (bump-dispute (get employer j))
               (match (get worker j)
                 w (bump-dispute w)
                 false)
               (ok true))))
    (err E-NOT-FOUND))
)

(define-public (rate-worker (job-id uint) (rating uint))
  (if (or (< rating u1) (> rating u5))
      (err E-BAD-RATING)
      (match (ensure-employer job-id)
        j (if (is-eq (get paid j) true)
               (match (get worker j)
                 w (match (record-rating job-id tx-sender)
                       okv (let ((rep (default-to ZERO-REP (map-get? reputation { who: w }))))
                              (map-set reputation { who: w }
                                { employer-score: (get employer-score rep)
                                  , worker-score: (+ (get worker-score rep) rating)
                                  , completed: (get completed rep)
                                  , disputes: (get disputes rep)
                                  , ratings: (+ (get ratings rep) u1) })
                              (ok true))
                       errc (err errc))
                 (err E-NO-WORKER))
               (err E-ALREADY-PAID))
        err-val (err err-val)))
)

(define-public (rate-employer (job-id uint) (rating uint))
  (if (or (< rating u1) (> rating u5))
      (err E-BAD-RATING)
      (match (ensure-worker job-id)
        j (if (is-eq (get paid j) true)
               (match (record-rating job-id tx-sender)
                 okv (let ((rep (default-to ZERO-REP (map-get? reputation { who: (get employer j) }))))
                        (map-set reputation { who: (get employer j) }
                          { employer-score: (+ (get employer-score rep) rating)
                            , worker-score: (get worker-score rep)
                            , completed: (get completed rep)
                            , disputes: (get disputes rep)
                            , ratings: (+ (get ratings rep) u1) })
                        (ok true))
                 errc (err errc))
               (err E-ALREADY-PAID))
        err-val (err err-val)))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Additional read-only helpers for clients and indexers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (is-open (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (is-eq (get status j) STATUS-OPEN)
    false))

(define-read-only (is-assigned (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (is-eq (get status j) STATUS-ASSIGNED)
    false))

(define-read-only (is-completed (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (is-eq (get status j) STATUS-COMPLETED)
    false))

(define-read-only (is-canceled (job-id uint))
  (match (map-get? jobs { id: job-id })
    j (is-eq (get status j) STATUS-CANCELED)
    false))

(define-read-only (can-rate-worker (job-id uint) (who principal))
  (match (map-get? jobs { id: job-id })
    j (and (is-eq (get employer j) who)
           (is-eq (get paid j) true)
           (not (is-some (map-get? ratings { job-id: job-id, rater: who }))))
    false))

(define-read-only (can-rate-employer (job-id uint) (who principal))
  (match (map-get? jobs { id: job-id })
    j (match (get worker j)
        w (and (is-eq w who)
               (is-eq (get paid j) true)
               (not (is-some (map-get? ratings { job-id: job-id, rater: who }))))
        false)
    false))
