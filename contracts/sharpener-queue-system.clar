;; Basic Pencil Sharpener Queue
;; Shared tool usage system with fair access and maintenance coordination

(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-ALREADY-IN-QUEUE (err u102))
(define-constant ERR-QUEUE-FULL (err u103))
(define-constant ERR-INVALID-RATING (err u104))

(define-data-var queue-max-size uint u10)
(define-data-var sharpness-level uint u100)
(define-data-var last-cleaning-block uint u0)
(define-data-var cleaning-interval uint u1000)

(define-map usage-queue uint principal)
(define-map queue-position principal uint)
(define-map usage-history principal {last-used: uint, usage-count: uint})
(define-map maintenance-log uint {cleaner: principal, sharpness-before: uint, sharpness-after: uint})

(define-data-var queue-length uint u0)
(define-data-var next-position uint u1)
(define-data-var maintenance-counter uint u0)

(define-read-only (get-queue-status)
  {
    queue-length: (var-get queue-length),
    sharpness-level: (var-get sharpness-level),
    blocks-since-cleaning: (- stacks-block-height (var-get last-cleaning-block)),
    cleaning-due: (>= (- stacks-block-height (var-get last-cleaning-block)) (var-get cleaning-interval))
  })

(define-read-only (get-user-position (user principal))
  (map-get? queue-position user))

(define-read-only (get-usage-stats (user principal))
  (default-to {last-used: u0, usage-count: u0} (map-get? usage-history user)))

(define-public (join-queue)
  (let (
    (current-length (var-get queue-length))
    (position (var-get next-position))
  )
    (asserts! (< current-length (var-get queue-max-size)) ERR-QUEUE-FULL)
    (asserts! (is-none (map-get? queue-position tx-sender)) ERR-ALREADY-IN-QUEUE)

    (map-set usage-queue position tx-sender)
    (map-set queue-position tx-sender position)
    (var-set queue-length (+ current-length u1))
    (var-set next-position (+ position u1))
    (ok position)))

(define-public (leave-queue)
  (match (map-get? queue-position tx-sender)
    position (begin
      (map-delete usage-queue position)
      (map-delete queue-position tx-sender)
      (var-set queue-length (- (var-get queue-length) u1))
      (ok true))
    ERR-NOT-FOUND))

(define-public (use-sharpener)
  (let (
    (user-position (unwrap! (map-get? queue-position tx-sender) ERR-NOT-FOUND))
    (first-in-line (map-get? usage-queue u1))
    (current-stats (get-usage-stats tx-sender))
  )
    (asserts! (is-some first-in-line) ERR-NOT-FOUND)
    (asserts! (is-eq (some tx-sender) first-in-line) ERR-UNAUTHORIZED)

    (map-delete usage-queue u1)
    (map-delete queue-position tx-sender)
    (var-set queue-length (- (var-get queue-length) u1))
    (var-set sharpness-level (- (var-get sharpness-level) u5))

    (map-set usage-history tx-sender {
      last-used: stacks-block-height,
      usage-count: (+ (get usage-count current-stats) u1)
    })

    (ok (var-get sharpness-level))))

(define-public (perform-cleaning)
  (let (
    (current-sharpness (var-get sharpness-level))
    (counter (var-get maintenance-counter))
  )
    (asserts! (< current-sharpness u50) ERR-UNAUTHORIZED)

    (var-set sharpness-level u100)
    (var-set last-cleaning-block stacks-block-height)
    (var-set maintenance-counter (+ counter u1))

    (map-set maintenance-log counter {
      cleaner: tx-sender,
      sharpness-before: current-sharpness,
      sharpness-after: u100
    })

    (ok true)))

(define-public (rate-sharpness (rating uint))
  (begin
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-RATING)
    (asserts! (is-some (map-get? usage-history tx-sender)) ERR-UNAUTHORIZED)

    (var-set sharpness-level
      (if (< rating u3)
        (- (var-get sharpness-level) u10)
        (+ (var-get sharpness-level) u5)))

    (ok (var-get sharpness-level))))
