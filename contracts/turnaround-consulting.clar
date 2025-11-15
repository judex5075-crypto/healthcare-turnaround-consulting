(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_CLIENT_NOT_FOUND (err u101))
(define-constant ERR_PLAN_NOT_FOUND (err u102))

(define-data-var admin principal tx-sender)

(define-map clients
  uint
  {
    name: (string-ascii 64),
    region: (string-ascii 32),
    segment: (string-ascii 32)
  })

(define-data-var next-client-id uint u1)

(define-map turnaround-plans
  uint
  {
    client-id: uint,
    lead-consultant: principal,
    focus-area: (string-ascii 32),
    baseline-losses: uint,
    target-margin: uint,
    status: (string-ascii 16)
  })

(define-data-var next-plan-id uint u1)

(define-map milestones
  uint
  {
    plan-id: uint,
    title: (string-ascii 64),
    kind: (string-ascii 32),
    completed: bool
  })

(define-data-var next-milestone-id uint u1)

(define-read-only (get-admin)
  (ok (var-get admin)))

(define-private (only-admin)
  (if (is-eq tx-sender (var-get admin))
      (ok true)
      ERR_UNAUTHORIZED))

(define-public (set-admin (new-admin principal))
  (begin
    (try! (only-admin))
    (var-set admin new-admin)
    (ok true)))

(define-public (register-client
    (name (string-ascii 64))
    (region (string-ascii 32))
    (segment (string-ascii 32)))
  (begin
    (try! (only-admin))
    (let ((id (var-get next-client-id)))
      (begin
        (map-set clients
          id
          {
            name: name,
            region: region,
            segment: segment
          })
        (var-set next-client-id (+ id u1))
        (ok id)))))

(define-read-only (get-client (id uint))
  (map-get? clients id))

(define-public (create-plan
    (client-id uint)
    (focus-area (string-ascii 32))
    (baseline-losses uint)
    (target-margin uint))
  (begin
    (try! (only-admin))
    (match (map-get? clients client-id)
      client
        (let ((id (var-get next-plan-id)))
          (begin
            (map-set turnaround-plans
              id
              {
                client-id: client-id,
                lead-consultant: tx-sender,
                focus-area: focus-area,
                baseline-losses: baseline-losses,
                target-margin: target-margin,
                status: "draft"
              })
            (var-set next-plan-id (+ id u1))
            (ok id)))
      ERR_CLIENT_NOT_FOUND)))

(define-read-only (get-plan (id uint))
  (map-get? turnaround-plans id))

(define-public (update-plan-status
    (plan-id uint)
    (new-status (string-ascii 16)))
  (begin
    (try! (only-admin))
    (match (map-get? turnaround-plans plan-id)
      plan
        (begin
          (map-set turnaround-plans
            plan-id
            {
              client-id: (get client-id plan),
              lead-consultant: (get lead-consultant plan),
              focus-area: (get focus-area plan),
              baseline-losses: (get baseline-losses plan),
              target-margin: (get target-margin plan),
              status: new-status
            })
          (ok true))
      ERR_PLAN_NOT_FOUND)))

(define-public (add-milestone
    (plan-id uint)
    (title (string-ascii 64))
    (kind (string-ascii 32)))
  (begin
    (try! (only-admin))
    (match (map-get? turnaround-plans plan-id)
      plan
        (let ((id (var-get next-milestone-id)))
          (begin
            (map-set milestones
              id
              {
                plan-id: plan-id,
                title: title,
                kind: kind,
                completed: false
              })
            (var-set next-milestone-id (+ id u1))
            (ok id)))
      ERR_PLAN_NOT_FOUND)))

(define-public (mark-milestone-complete (milestone-id uint))
  (begin
    (try! (only-admin))
    (match (map-get? milestones milestone-id)
      m
        (begin
          (map-set milestones
            milestone-id
            {
              plan-id: (get plan-id m),
              title: (get title m),
              kind: (get kind m),
              completed: true
            })
          (ok true))
      ERR_PLAN_NOT_FOUND)))

(define-read-only (get-milestone (id uint))
  (map-get? milestones id))

(define-read-only (estimate-recovery
    (baseline-losses uint)
    (target-margin uint))
  (ok (+ baseline-losses target-margin)))

