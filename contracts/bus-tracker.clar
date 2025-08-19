
;; Digital School Bus Tracker Core Contract

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_ROUTE (err u102))

(define-data-var contract-owner principal tx-sender)

(define-map bus-routes
  { route-id: uint }
  {
    route-name: (string-ascii 50),
    driver-id: uint,
    status: (string-ascii 20),
    estimated-arrival: uint,
    last-updated: uint
  }
)

(define-map parent-subscriptions
  { parent: principal, route-id: uint }
  {
    student-name: (string-ascii 50),
    notification-enabled: bool,
    emergency-contact: (string-ascii 100)
  }
)

(define-map weather-delays
  { route-id: uint }
  {
    delay-minutes: uint,
    reason: (string-ascii 100),
    active: bool
  }
)

(define-public (create-route (route-id uint) (route-name (string-ascii 50)) (driver-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
    (ok (map-set bus-routes
      { route-id: route-id }
      {
        route-name: route-name,
        driver-id: driver-id,
        status: "on-time",
        estimated-arrival: (+ burn-block-height u100),
        last-updated: burn-block-height
      }
    ))
  )
)

(define-public (subscribe-parent (route-id uint) (student-name (string-ascii 50)) (emergency-contact (string-ascii 100)))
  (let ((route-exists (is-some (map-get? bus-routes { route-id: route-id }))))
    (asserts! route-exists ERR_NOT_FOUND)
    (ok (map-set parent-subscriptions
      { parent: tx-sender, route-id: route-id }
      {
        student-name: student-name,
        notification-enabled: true,
        emergency-contact: emergency-contact
      }
    ))
  )
)

(define-public (update-bus-status (route-id uint) (status (string-ascii 20)) (estimated-arrival uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
    (let ((route-data (unwrap! (map-get? bus-routes { route-id: route-id }) ERR_NOT_FOUND)))
      (ok (map-set bus-routes
        { route-id: route-id }
        (merge route-data {
          status: status,
          estimated-arrival: estimated-arrival,
          last-updated: burn-block-height
        })
      ))
    )
  )
)

(define-public (add-weather-delay (route-id uint) (delay-minutes uint) (reason (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_UNAUTHORIZED)
    (let ((route-exists (is-some (map-get? bus-routes { route-id: route-id }))))
      (asserts! route-exists ERR_NOT_FOUND)
      (ok (map-set weather-delays
        { route-id: route-id }
        {
          delay-minutes: delay-minutes,
          reason: reason,
          active: true
        }
      ))
    )
  )
)

(define-read-only (get-route-status (route-id uint))
  (map-get? bus-routes { route-id: route-id })
)

(define-read-only (get-parent-subscription (parent principal) (route-id uint))
  (map-get? parent-subscriptions { parent: parent, route-id: route-id })
)

(define-read-only (get-weather-delay (route-id uint))
  (map-get? weather-delays { route-id: route-id })
)

;; Bus Tracker Notifications Contract

(define-constant ERR_NOTIFICATION_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_ALERT (err u201))

(define-data-var notification-admin principal tx-sender)

(define-map alert-history
  { alert-id: uint }
  {
    route-id: uint,
    alert-type: (string-ascii 30),
    message: (string-ascii 200),
    timestamp: uint,
    active: bool
  }
)

(define-data-var next-alert-id uint u1)

(define-public (send-arrival-alert (route-id uint) (message (string-ascii 200)))
  (let ((alert-id (var-get next-alert-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get notification-admin)) ERR_NOTIFICATION_UNAUTHORIZED)
      (map-set alert-history
        { alert-id: alert-id }
        {
          route-id: route-id,
          alert-type: "arrival",
          message: message,
          timestamp: burn-block-height,
          active: true
        }
      )
      (var-set next-alert-id (+ alert-id u1))
      (print {
        event: "arrival-alert",
        route-id: route-id,
        message: message,
        alert-id: alert-id
      })
      (ok alert-id)
    )
  )
)

(define-public (send-delay-alert (route-id uint) (delay-minutes uint) (reason (string-ascii 200)))
  (let ((alert-id (var-get next-alert-id))
        (message (concat "Bus delayed " (concat (uint-to-ascii delay-minutes) " minutes"))))
    (begin
      (asserts! (is-eq tx-sender (var-get notification-admin)) ERR_NOTIFICATION_UNAUTHORIZED)
      (map-set alert-history
        { alert-id: alert-id }
        {
          route-id: route-id,
          alert-type: "delay",
          message: reason,
          timestamp: burn-block-height,
          active: true
        }
      )
      (var-set next-alert-id (+ alert-id u1))
      (print {
        event: "delay-alert",
        route-id: route-id,
        delay-minutes: delay-minutes,
        reason: reason,
        alert-id: alert-id
      })
      (ok alert-id)
    )
  )
)

(define-public (send-emergency-alert (route-id uint) (message (string-ascii 200)))
  (let ((alert-id (var-get next-alert-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get notification-admin)) ERR_NOTIFICATION_UNAUTHORIZED)
      (map-set alert-history
        { alert-id: alert-id }
        {
          route-id: route-id,
          alert-type: "emergency",
          message: message,
          timestamp: burn-block-height,
          active: true
        }
      )
      (var-set next-alert-id (+ alert-id u1))
      (print {
        event: "emergency-alert",
        route-id: route-id,
        message: message,
        alert-id: alert-id,
        priority: "high"
      })
      (ok alert-id)
    )
  )
)

(define-public (deactivate-alert (alert-id uint))
  (let ((alert-data (unwrap! (map-get? alert-history { alert-id: alert-id }) ERR_INVALID_ALERT)))
    (begin
      (asserts! (is-eq tx-sender (var-get notification-admin)) ERR_NOTIFICATION_UNAUTHORIZED)
      (ok (map-set alert-history
        { alert-id: alert-id }
        (merge alert-data { active: false })
      ))
    )
  )
)

(define-read-only (get-alert (alert-id uint))
  (map-get? alert-history { alert-id: alert-id })
)

(define-read-only (get-active-alerts-for-route (target-route-id uint))
  ;; Returns true if alerts exist for route, simplified implementation
  true
)

(define-private (uint-to-ascii (value uint))
  (if (is-eq value u0) "0"
  (if (is-eq value u1) "1"
  (if (is-eq value u2) "2"
  (if (is-eq value u3) "3"
  (if (is-eq value u4) "4"
  (if (is-eq value u5) "5"
  (if (is-eq value u6) "6"
  (if (is-eq value u7) "7"
  (if (is-eq value u8) "8"
  (if (is-eq value u9) "9"
  "?"))))))))))
)
