;; Simple Morning Carpool Queue
;; School drop-off line organization with time slots and emergency contacts

;; Error codes
(define-constant err-unauthorized (err u100))
(define-constant err-slot-taken (err u101))
(define-constant err-invalid-slot (err u102))
(define-constant err-not-found (err u103))

;; Data maps
(define-map time-slots
  { slot-id: uint }
  { driver: principal, start-time: uint, student-count: uint })

(define-map driver-info
  { driver: principal }
  { emergency-contact: (string-ascii 20), phone: (string-ascii 15) })

(define-map alternate-drivers
  { primary: principal, alternate: principal }
  { authorized: bool, expires: uint })

;; Data vars
(define-data-var next-slot-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Read-only functions
(define-read-only (get-slot (slot-id uint))
  (map-get? time-slots { slot-id: slot-id }))

(define-read-only (get-driver-info (driver principal))
  (map-get? driver-info { driver: driver }))

(define-read-only (is-alternate-authorized (primary principal) (alternate principal))
  (default-to false
    (get authorized
      (map-get? alternate-drivers { primary: primary, alternate: alternate }))))

;; Public functions
(define-public (register-slot (start-time uint) (student-count uint))
  (let ((slot-id (var-get next-slot-id)))
    (asserts! (<= student-count u5) err-invalid-slot)
    (map-set time-slots
      { slot-id: slot-id }
      { driver: tx-sender, start-time: start-time, student-count: student-count })
    (var-set next-slot-id (+ slot-id u1))
    (ok slot-id)))

(define-public (update-emergency-info (contact (string-ascii 20)) (phone (string-ascii 15)))
  (ok (map-set driver-info
    { driver: tx-sender }
    { emergency-contact: contact, phone: phone })))

(define-public (authorize-alternate (alternate principal) (expires uint))
  (ok (map-set alternate-drivers
    { primary: tx-sender, alternate: alternate }
    { authorized: true, expires: expires })))

(define-public (cancel-slot (slot-id uint))
  (let ((slot (unwrap! (get-slot slot-id) err-not-found)))
    (asserts! (or (is-eq tx-sender (get driver slot))
                  (is-alternate-authorized (get driver slot) tx-sender))
              err-unauthorized)
    (ok (map-delete time-slots { slot-id: slot-id }))))

(define-public (transfer-slot (slot-id uint) (new-driver principal))
  (let ((slot (unwrap! (get-slot slot-id) err-not-found)))
    (asserts! (is-eq tx-sender (get driver slot)) err-unauthorized)
    (ok (map-set time-slots
      { slot-id: slot-id }
      (merge slot { driver: new-driver })))))
