;; Therapeutic Community Network - Support Groups for Health Conditions
;; A decentralized platform for creating and managing therapeutic support communities

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_PARAMS (err u103))
(define-constant ERR_GROUP_FULL (err u104))
(define-constant ERR_NOT_MEMBER (err u105))
(define-constant ERR_SESSION_ENDED (err u106))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u107))

;; Data Variables
(define-data-var next-group-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var platform-fee uint u1000000) ;; 1 STX in microSTX
(define-data-var min-reputation-to-create uint u50)

;; Data Maps
(define-map users 
  principal 
  {
    username: (string-ascii 50),
    reputation: uint,
    groups-joined: uint,
    sessions-attended: uint,
    is-verified: bool,
    registration-time: uint
  }
)

(define-map health-conditions 
  (string-ascii 50)
  {
    is-approved: bool,
    groups-count: uint,
    total-members: uint
  }
)

(define-map support-groups 
  uint 
  {
    name: (string-ascii 100),
    condition: (string-ascii 50),
    facilitator: principal,
    description: (string-ascii 500),
    max-members: uint,
    current-members: uint,
    is-private: bool,
    creation-time: uint,
    is-active: bool,
    meeting-schedule: (string-ascii 100)
  }
)

(define-map group-members 
  {group-id: uint, member: principal}
  {
    join-time: uint,
    attendance-count: uint,
    contribution-score: uint,
    is-moderator: bool
  }
)

(define-map therapy-sessions 
  uint 
  {
    group-id: uint,
    facilitator: principal,
    topic: (string-ascii 200),
    start-time: uint,
    duration: uint,
    max-participants: uint,
    current-participants: uint,
    is-active: bool,
    session-type: (string-ascii 20)
  }
)

(define-map session-participants 
  {session-id: uint, participant: principal}
  {
    join-time: uint,
    feedback-score: uint,
    has-completed: bool
  }
)

(define-map group-resources 
  {group-id: uint, resource-id: uint}
  {
    title: (string-ascii 100),
    content-hash: (string-ascii 64),
    uploader: principal,
    upload-time: uint,
    resource-type: (string-ascii 20)
  }
)

;; Read-Only Functions
(define-read-only (get-user-info (user principal))
  (map-get? users user)
)

(define-read-only (get-support-group (group-id uint))
  (map-get? support-groups group-id)
)

(define-read-only (get-health-condition (condition (string-ascii 50)))
  (map-get? health-conditions condition)
)

(define-read-only (get-session-info (session-id uint))
  (map-get? therapy-sessions session-id)
)

(define-read-only (is-group-member (group-id uint) (member principal))
  (is-some (map-get? group-members {group-id: group-id, member: member}))
)

(define-read-only (get-member-info (group-id uint) (member principal))
  (map-get? group-members {group-id: group-id, member: member})
)

(define-read-only (get-user-reputation (user principal))
  (default-to u0 (get reputation (map-get? users user)))
)

(define-read-only (get-platform-stats)
  {
    total-groups: (- (var-get next-group-id) u1),
    total-sessions: (- (var-get next-session-id) u1),
    platform-fee: (var-get platform-fee),
    min-reputation: (var-get min-reputation-to-create)
  }
)

;; Public Functions

;; User Registration
(define-public (register-user (username (string-ascii 50)))
  (let ((user-exists (is-some (map-get? users tx-sender))))
    (if user-exists
      ERR_ALREADY_EXISTS
      (ok (map-set users tx-sender {
        username: username,
        reputation: u10,
        groups-joined: u0,
        sessions-attended: u0,
        is-verified: false,
        registration-time: block-height
      }))
    )
  )
)

;; Health Condition Management
(define-public (add-health-condition (condition (string-ascii 50)))
  (if (is-eq tx-sender CONTRACT_OWNER)
    (ok (map-set health-conditions condition {
      is-approved: true,
      groups-count: u0,
      total-members: u0
    }))
    ERR_UNAUTHORIZED
  )
)

;; Support Group Creation
(define-public (create-support-group 
  (name (string-ascii 100))
  (condition (string-ascii 50))
  (description (string-ascii 500))
  (max-members uint)
  (is-private bool)
  (schedule (string-ascii 100))
)
  (let (
    (group-id (var-get next-group-id))
    (user-rep (get-user-reputation tx-sender))
    (condition-exists (is-some (map-get? health-conditions condition)))
  )
    (if (and 
          (>= user-rep (var-get min-reputation-to-create))
          condition-exists
          (> max-members u0)
        )
      (begin
        (map-set support-groups group-id {
          name: name,
          condition: condition,
          facilitator: tx-sender,
          description: description,
          max-members: max-members,
          current-members: u1,
          is-private: is-private,
          creation-time: block-height,
          is-active: true,
          meeting-schedule: schedule
        })
        (map-set group-members 
          {group-id: group-id, member: tx-sender}
          {
            join-time: block-height,
            attendance-count: u0,
            contribution-score: u0,
            is-moderator: true
          }
        )
        (var-set next-group-id (+ group-id u1))
        (update-user-groups-joined tx-sender)
        (update-condition-stats condition u1)
        (ok group-id)
      )
      ERR_INSUFFICIENT_REPUTATION
    )
  )
)

;; Join Support Group
(define-public (join-support-group (group-id uint))
  (let (
    (group (unwrap! (map-get? support-groups group-id) ERR_NOT_FOUND))
    (is-member (is-group-member group-id tx-sender))
    (user-exists (is-some (map-get? users tx-sender)))
  )
    (if (and 
          user-exists
          (not is-member)
          (get is-active group)
          (< (get current-members group) (get max-members group))
        )
      (begin
        (map-set group-members 
          {group-id: group-id, member: tx-sender}
          {
            join-time: block-height,
            attendance-count: u0,
            contribution-score: u0,
            is-moderator: false
          }
        )
        (map-set support-groups group-id
          (merge group {current-members: (+ (get current-members group) u1)})
        )
        (update-user-groups-joined tx-sender)
        (ok true)
      )
      (if is-member ERR_ALREADY_EXISTS ERR_GROUP_FULL)
    )
  )
)

;; Create Therapy Session
(define-public (create-therapy-session 
  (group-id uint)
  (topic (string-ascii 200))
  (duration uint)
  (max-participants uint)
  (session-type (string-ascii 20))
)
  (let (
    (group (unwrap! (map-get? support-groups group-id) ERR_NOT_FOUND))
    (member-info (unwrap! (map-get? group-members {group-id: group-id, member: tx-sender}) ERR_NOT_MEMBER))
    (session-id (var-get next-session-id))
  )
    (if (and 
          (get is-active group)
          (or (is-eq tx-sender (get facilitator group)) (get is-moderator member-info))
        )
      (begin
        (map-set therapy-sessions session-id {
          group-id: group-id,
          facilitator: tx-sender,
          topic: topic,
          start-time: block-height,
          duration: duration,
          max-participants: max-participants,
          current-participants: u0,
          is-active: true,
          session-type: session-type
        })
        (var-set next-session-id (+ session-id u1))
        (ok session-id)
      )
      ERR_UNAUTHORIZED
    )
  )
)

;; Join Therapy Session
(define-public (join-therapy-session (session-id uint))
  (let (
    (session (unwrap! (map-get? therapy-sessions session-id) ERR_NOT_FOUND))
    (group-id (get group-id session))
    (is-member (is-group-member group-id tx-sender))
    (already-joined (is-some (map-get? session-participants {session-id: session-id, participant: tx-sender})))
  )
    (if (and 
          is-member
          (not already-joined)
          (get is-active session)
          (< (get current-participants session) (get max-participants session))
        )
      (begin
        (map-set session-participants 
          {session-id: session-id, participant: tx-sender}
          {
            join-time: block-height,
            feedback-score: u0,
            has-completed: false
          }
        )
        (map-set therapy-sessions session-id
          (merge session {current-participants: (+ (get current-participants session) u1)})
        )
        (ok true)
      )
      ERR_NOT_MEMBER
    )
  )
)

;; Complete Session and Award Reputation
(define-public (complete-session (session-id uint) (feedback-score uint))
  (let (
    (session (unwrap! (map-get? therapy-sessions session-id) ERR_NOT_FOUND))
    (participant-data (unwrap! (map-get? session-participants {session-id: session-id, participant: tx-sender}) ERR_NOT_MEMBER))
  )
    (if (and 
          (get is-active session)
          (not (get has-completed participant-data))
          (<= feedback-score u5)
        )
      (begin
        (map-set session-participants 
          {session-id: session-id, participant: tx-sender}
          (merge participant-data {
            has-completed: true,
            feedback-score: feedback-score
          })
        )
        (award-reputation tx-sender u5)
        (update-user-sessions-attended tx-sender)
        (ok true)
      )
      ERR_SESSION_ENDED
    )
  )
)

;; Private Helper Functions
(define-private (update-user-groups-joined (user principal))
  (let ((user-data (unwrap! (map-get? users user) false)))
    (map-set users user 
      (merge user-data {groups-joined: (+ (get groups-joined user-data) u1)})
    )
  )
)

(define-private (update-user-sessions-attended (user principal))
  (let ((user-data (unwrap! (map-get? users user) false)))
    (map-set users user 
      (merge user-data {sessions-attended: (+ (get sessions-attended user-data) u1)})
    )
  )
)

(define-private (award-reputation (user principal) (points uint))
  (let ((user-data (unwrap! (map-get? users user) false)))
    (map-set users user 
      (merge user-data {reputation: (+ (get reputation user-data) points)})
    )
  )
)

(define-private (update-condition-stats (condition (string-ascii 50)) (member-increment uint))
  (let ((condition-data (unwrap! (map-get? health-conditions condition) false)))
    (map-set health-conditions condition
      (merge condition-data {
        groups-count: (+ (get groups-count condition-data) u1),
        total-members: (+ (get total-members condition-data) member-increment)
      })
    )
  )
)

;; Administrative Functions
(define-public (update-platform-fee (new-fee uint))
  (if (is-eq tx-sender CONTRACT_OWNER)
    (ok (var-set platform-fee new-fee))
    ERR_UNAUTHORIZED
  )
)

(define-public (verify-user (user principal))
  (if (is-eq tx-sender CONTRACT_OWNER)
    (let ((user-data (unwrap! (map-get? users user) ERR_NOT_FOUND)))
      (ok (map-set users user (merge user-data {is-verified: true})))
    )
    ERR_UNAUTHORIZED
  )
)

(define-public (deactivate-group (group-id uint))
  (let ((group (unwrap! (map-get? support-groups group-id) ERR_NOT_FOUND)))
    (if (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender (get facilitator group)))
      (ok (map-set support-groups group-id (merge group {is-active: false})))
      ERR_UNAUTHORIZED
    )
  )
)