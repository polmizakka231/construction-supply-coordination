;; Construction Supply Coordination Smart Contract
;; Manages building materials, delivery scheduling, storage tracking, and supplier performance

;; Constants
(define-constant ERR-UNAUTHORIZED (err u1001))
(define-constant ERR-INVALID-PROJECT (err u1002))
(define-constant ERR-INVALID-DELIVERY (err u1003))
(define-constant ERR-INVALID-SUPPLIER (err u1004))
(define-constant ERR-INSUFFICIENT-STORAGE (err u1005))
(define-constant ERR-MATERIAL-NOT-FOUND (err u1006))
(define-constant ERR-DELIVERY-NOT-FOUND (err u1007))
(define-constant ERR-INVALID-RATING (err u1008))

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-delivery-id uint u1)
(define-data-var next-material-id uint u1)

;; Data Maps
(define-map projects
  uint
  {
    owner: principal,
    name: (string-ascii 64),
    location: (string-ascii 128),
    total-storage-capacity: uint,
    used-storage-capacity: uint,
    active: bool
  })

(define-map materials
  uint
  {
    project-id: uint,
    name: (string-ascii 64),
    category: (string-ascii 32),
    quantity: uint,
    unit: (string-ascii 16),
    supplier: principal,
    storage-required: uint,
    waste-generated: uint
  })

(define-map deliveries
  uint
  {
    project-id: uint,
    material-id: uint,
    supplier: principal,
    scheduled-date: uint,
    actual-date: (optional uint),
    quantity: uint,
    status: (string-ascii 16),
    on-time: (optional bool)
  })

(define-map supplier-performance
  principal
  {
    total-deliveries: uint,
    on-time-deliveries: uint,
    total-rating-points: uint,
    rating-count: uint,
    waste-efficiency-score: uint
  })

(define-map project-waste-tracking
  uint
  {
    total-waste: uint,
    recycled-waste: uint,
    disposal-cost: uint
  })

;; Project Management Functions
(define-public (create-project (name (string-ascii 64)) (location (string-ascii 128)) (storage-capacity uint))
  (let ((project-id (var-get next-project-id)))
    (map-set projects project-id {
      owner: tx-sender,
      name: name,
      location: location,
      total-storage-capacity: storage-capacity,
      used-storage-capacity: u0,
      active: true
    })
    (map-set project-waste-tracking project-id {
      total-waste: u0,
      recycled-waste: u0,
      disposal-cost: u0
    })
    (var-set next-project-id (+ project-id u1))
    (ok project-id)))

(define-public (update-project-storage (project-id uint) (new-capacity uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR-INVALID-PROJECT)))
    (if (is-eq (get owner project) tx-sender)
      (begin
        (map-set projects project-id (merge project { total-storage-capacity: new-capacity }))
        (ok true))
      ERR-UNAUTHORIZED)))

;; Material Management Functions
(define-public (add-material (project-id uint) (name (string-ascii 64)) (category (string-ascii 32)) 
                           (quantity uint) (unit (string-ascii 16)) (supplier principal) (storage-required uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR-INVALID-PROJECT))
        (material-id (var-get next-material-id))
        (new-used-capacity (+ (get used-storage-capacity project) storage-required)))
    (if (is-eq (get owner project) tx-sender)
      (if (<= new-used-capacity (get total-storage-capacity project))
        (begin
          (map-set materials material-id {
            project-id: project-id,
            name: name,
            category: category,
            quantity: quantity,
            unit: unit,
            supplier: supplier,
            storage-required: storage-required,
            waste-generated: u0
          })
          (map-set projects project-id (merge project { used-storage-capacity: new-used-capacity }))
          (var-set next-material-id (+ material-id u1))
          (ok material-id))
        ERR-INSUFFICIENT-STORAGE)
      ERR-UNAUTHORIZED)))

(define-public (update-material-waste (material-id uint) (waste-amount uint))
  (let ((material (unwrap! (map-get? materials material-id) ERR-MATERIAL-NOT-FOUND))
        (project (unwrap! (map-get? projects (get project-id material)) ERR-INVALID-PROJECT)))
    (if (is-eq (get owner project) tx-sender)
      (begin
        (map-set materials material-id (merge material { waste-generated: waste-amount }))
        (ok true))
      ERR-UNAUTHORIZED)))

;; Delivery Scheduling Functions
(define-public (schedule-delivery (project-id uint) (material-id uint) (supplier principal) 
                                 (scheduled-date uint) (quantity uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR-INVALID-PROJECT))
        (material (unwrap! (map-get? materials material-id) ERR-MATERIAL-NOT-FOUND))
        (delivery-id (var-get next-delivery-id)))
    (if (is-eq (get owner project) tx-sender)
      (if (is-eq (get project-id material) project-id)
        (begin
          (map-set deliveries delivery-id {
            project-id: project-id,
            material-id: material-id,
            supplier: supplier,
            scheduled-date: scheduled-date,
            actual-date: none,
            quantity: quantity,
            status: "scheduled",
            on-time: none
          })
          (var-set next-delivery-id (+ delivery-id u1))
          (ok delivery-id))
        ERR-MATERIAL-NOT-FOUND)
      ERR-UNAUTHORIZED)))

(define-public (confirm-delivery (delivery-id uint) (actual-date uint))
  (let ((delivery (unwrap! (map-get? deliveries delivery-id) ERR-DELIVERY-NOT-FOUND))
        (project (unwrap! (map-get? projects (get project-id delivery)) ERR-INVALID-PROJECT))
        (is-on-time (<= actual-date (get scheduled-date delivery))))
    (if (is-eq (get owner project) tx-sender)
      (begin
        (map-set deliveries delivery-id (merge delivery {
          actual-date: (some actual-date),
          status: "delivered",
          on-time: (some is-on-time)
        }))
        (update-supplier-delivery-performance (get supplier delivery) is-on-time)
        (ok true))
      ERR-UNAUTHORIZED)))

;; Supplier Performance Functions
(define-private (update-supplier-delivery-performance (supplier principal) (on-time bool))
  (let ((current-perf (default-to 
                       { total-deliveries: u0, on-time-deliveries: u0, total-rating-points: u0, 
                         rating-count: u0, waste-efficiency-score: u0 }
                       (map-get? supplier-performance supplier))))
    (map-set supplier-performance supplier {
      total-deliveries: (+ (get total-deliveries current-perf) u1),
      on-time-deliveries: (+ (get on-time-deliveries current-perf) (if on-time u1 u0)),
      total-rating-points: (get total-rating-points current-perf),
      rating-count: (get rating-count current-perf),
      waste-efficiency-score: (get waste-efficiency-score current-perf)
    })
    true))

(define-public (rate-supplier (supplier principal) (rating uint))
  (if (and (>= rating u1) (<= rating u5))
    (let ((current-perf (default-to 
                         { total-deliveries: u0, on-time-deliveries: u0, total-rating-points: u0, 
                           rating-count: u0, waste-efficiency-score: u0 }
                         (map-get? supplier-performance supplier))))
      (map-set supplier-performance supplier (merge current-perf {
        total-rating-points: (+ (get total-rating-points current-perf) rating),
        rating-count: (+ (get rating-count current-perf) u1)
      }))
      (ok true))
    ERR-INVALID-RATING))

;; Waste Tracking Functions
(define-public (update-waste-tracking (project-id uint) (total-waste uint) (recycled-waste uint) (disposal-cost uint))
  (let ((project (unwrap! (map-get? projects project-id) ERR-INVALID-PROJECT)))
    (if (is-eq (get owner project) tx-sender)
      (begin
        (map-set project-waste-tracking project-id {
          total-waste: total-waste,
          recycled-waste: recycled-waste,
          disposal-cost: disposal-cost
        })
        (ok true))
      ERR-UNAUTHORIZED)))

;; Read-only Functions
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id))

(define-read-only (get-material (material-id uint))
  (map-get? materials material-id))

(define-read-only (get-delivery (delivery-id uint))
  (map-get? deliveries delivery-id))

(define-read-only (get-supplier-performance (supplier principal))
  (map-get? supplier-performance supplier))

(define-read-only (get-project-waste (project-id uint))
  (map-get? project-waste-tracking project-id))

(define-read-only (calculate-supplier-rating (supplier principal))
  (let ((perf (map-get? supplier-performance supplier)))
    (match perf
      performance
        (if (> (get rating-count performance) u0)
          (some (/ (get total-rating-points performance) (get rating-count performance)))
          none)
      none)))

(define-read-only (get-storage-utilization (project-id uint))
  (let ((project (map-get? projects project-id)))
    (match project
      proj
        (if (> (get total-storage-capacity proj) u0)
          (some (/ (* (get used-storage-capacity proj) u100) (get total-storage-capacity proj)))
          none)
      none)))


;; title: supply-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

