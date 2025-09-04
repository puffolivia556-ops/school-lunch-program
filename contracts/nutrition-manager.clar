;; School Lunch Program Management Contract
;; Manages meal planning, dietary restrictions, payment processing, and nutrition education

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-restriction (err u105))

;; Data Variables
(define-data-var next-meal-id uint u1)
(define-data-var next-student-id uint u1)
(define-data-var meal-cost uint u500) ;; Cost in microSTX

;; Data Maps

;; Student profiles with dietary restrictions and account balance
(define-map students
  { student-id: uint }
  {
    name: (string-ascii 50),
    grade: uint,
    dietary-restrictions: (list 5 (string-ascii 20)),
    balance: uint,
    parent-wallet: principal
  }
)

;; Meal plans with nutritional information
(define-map meal-plans
  { meal-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 200),
    calories: uint,
    protein-g: uint,
    carbs-g: uint,
    fat-g: uint,
    allergens: (list 10 (string-ascii 20)),
    available-date: uint,
    servings-available: uint,
    cost: uint
  }
)

;; Student meal selections
(define-map meal-selections
  { student-id: uint, date: uint }
  {
    meal-id: uint,
    selected-at: uint,
    paid: bool
  }
)

;; Nutrition education content
(define-map nutrition-content
  { content-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    age-group: (string-ascii 20),
    topic: (string-ascii 50)
  }
)

;; Read-only functions

;; Get student information
(define-read-only (get-student (student-id uint))
  (map-get? students { student-id: student-id })
)

;; Get meal plan details
(define-read-only (get-meal-plan (meal-id uint))
  (map-get? meal-plans { meal-id: meal-id })
)

;; Get student meal selection for a specific date
(define-read-only (get-meal-selection (student-id uint) (date uint))
  (map-get? meal-selections { student-id: student-id, date: date })
)

;; Get nutrition content
(define-read-only (get-nutrition-content (content-id uint))
  (map-get? nutrition-content { content-id: content-id })
)

;; Check if meal is suitable for student's dietary restrictions
(define-read-only (is-meal-suitable (student-id uint) (meal-id uint))
  (let (
    (student-data (unwrap! (get-student student-id) (err err-not-found)))
    (meal-data (unwrap! (get-meal-plan meal-id) (err err-not-found)))
    (restrictions (get dietary-restrictions student-data))
    (allergens (get allergens meal-data))
  )
    (ok (is-none (index-of allergens (unwrap-panic (element-at restrictions u0)))))
  )
)

;; Get current meal cost
(define-read-only (get-meal-cost)
  (var-get meal-cost)
)

;; Public functions

;; Register a new student
(define-public (register-student 
  (name (string-ascii 50))
  (grade uint)
  (dietary-restrictions (list 5 (string-ascii 20)))
  (parent-wallet principal)
)
  (let (
    (student-id (var-get next-student-id))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set students
      { student-id: student-id }
      {
        name: name,
        grade: grade,
        dietary-restrictions: dietary-restrictions,
        balance: u0,
        parent-wallet: parent-wallet
      }
    )
    (var-set next-student-id (+ student-id u1))
    (ok student-id)
  )
)

;; Create a new meal plan
(define-public (create-meal-plan
  (name (string-ascii 100))
  (description (string-ascii 200))
  (calories uint)
  (protein-g uint)
  (carbs-g uint)
  (fat-g uint)
  (allergens (list 10 (string-ascii 20)))
  (available-date uint)
  (servings-available uint)
)
  (let (
    (meal-id (var-get next-meal-id))
    (cost (var-get meal-cost))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set meal-plans
      { meal-id: meal-id }
      {
        name: name,
        description: description,
        calories: calories,
        protein-g: protein-g,
        carbs-g: carbs-g,
        fat-g: fat-g,
        allergens: allergens,
        available-date: available-date,
        servings-available: servings-available,
        cost: cost
      }
    )
    (var-set next-meal-id (+ meal-id u1))
    (ok meal-id)
  )
)

;; Add funds to student account
(define-public (add-funds (student-id uint) (amount uint))
  (let (
    (student-data (unwrap! (get-student student-id) err-not-found))
    (parent (get parent-wallet student-data))
    (current-balance (get balance student-data))
  )
    (asserts! (is-eq tx-sender parent) err-unauthorized)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set students
      { student-id: student-id }
      (merge student-data { balance: (+ current-balance amount) })
    )
    (ok (+ current-balance amount))
  )
)

;; Select meal for student
(define-public (select-meal (student-id uint) (meal-id uint) (date uint))
  (let (
    (student-data (unwrap! (get-student student-id) err-not-found))
    (meal-data (unwrap! (get-meal-plan meal-id) err-not-found))
    (parent (get parent-wallet student-data))
    (meal-cost-val (get cost meal-data))
    (student-balance (get balance student-data))
  )
    (asserts! (is-eq tx-sender parent) err-unauthorized)
    (asserts! (>= student-balance meal-cost-val) err-insufficient-funds)
    (asserts! (is-none (get-meal-selection student-id date)) err-already-exists)
    
    ;; Deduct cost from student balance
    (map-set students
      { student-id: student-id }
      (merge student-data { balance: (- student-balance meal-cost-val) })
    )
    
    ;; Record meal selection
    (map-set meal-selections
      { student-id: student-id, date: date }
      {
        meal-id: meal-id,
        selected-at: stacks-block-height,
        paid: true
      }
    )
    
    ;; Reduce available servings
    (map-set meal-plans
      { meal-id: meal-id }
      (merge meal-data { servings-available: (- (get servings-available meal-data) u1) })
    )
    
    (ok true)
  )
)

;; Add nutrition education content
(define-public (add-nutrition-content
  (content-id uint)
  (title (string-ascii 100))
  (description (string-ascii 300))
  (age-group (string-ascii 20))
  (topic (string-ascii 50))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? nutrition-content { content-id: content-id })) err-already-exists)
    (map-set nutrition-content
      { content-id: content-id }
      {
        title: title,
        description: description,
        age-group: age-group,
        topic: topic
      }
    )
    (ok true)
  )
)

;; Update meal cost (admin only)
(define-public (set-meal-cost (new-cost uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set meal-cost new-cost)
    (ok true)
  )
)

;; Cancel meal selection (within same day)
(define-public (cancel-meal-selection (student-id uint) (date uint))
  (let (
    (student-data (unwrap! (get-student student-id) err-not-found))
    (selection-data (unwrap! (get-meal-selection student-id date) err-not-found))
    (parent (get parent-wallet student-data))
    (meal-id (get meal-id selection-data))
    (meal-data (unwrap! (get-meal-plan meal-id) err-not-found))
  )
    (asserts! (is-eq tx-sender parent) err-unauthorized)
    (asserts! (is-eq date (+ (get selected-at selection-data) u1)) err-unauthorized) ;; Can only cancel on same day
    
    ;; Refund to student balance
    (map-set students
      { student-id: student-id }
      (merge student-data { balance: (+ (get balance student-data) (get cost meal-data)) })
    )
    
    ;; Increase available servings
    (map-set meal-plans
      { meal-id: meal-id }
      (merge meal-data { servings-available: (+ (get servings-available meal-data) u1) })
    )
    
    ;; Remove meal selection
    (map-delete meal-selections { student-id: student-id, date: date })
    
    (ok true)
  )
)


;; title: nutrition-manager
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

