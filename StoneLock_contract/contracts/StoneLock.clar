;; title: StoneLock
;; version: 1.0.0
;; summary: Construction material token system with quality verification
;; description: Mints tokens for construction materials, providing on-chain verification
;;              of concrete quality and origin for structural integrity derivatives.

;; traits
;;

;; token definitions
(define-fungible-token stonelock-token)

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-material-exists (err u102))
(define-constant err-material-not-found (err u103))
(define-constant err-invalid-quality (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-already-verified (err u106))
(define-constant err-not-verified (err u107))

;; Quality grade constants (0-100 scale)
(define-constant quality-grade-excellent u90)
(define-constant quality-grade-good u70)
(define-constant quality-grade-acceptable u50)

;; data vars
(define-data-var material-id-nonce uint u0)
(define-data-var total-materials-registered uint u0)

;; data maps
;; Material registry with quality and origin information
(define-map materials
    { material-id: uint }
    {
        material-type: (string-ascii 50),
        origin: (string-ascii 100),
        quality-grade: uint,
        quantity: uint,
        manufacturer: principal,
        verified: bool,
        verified-by: (optional principal),
        timestamp: uint
    }
)

;; Authorized verifiers who can certify material quality
(define-map authorized-verifiers principal bool)

;; Material ownership tracking
(define-map material-ownership
    { material-id: uint, owner: principal }
    { quantity: uint }
)

;; Track total tokens minted per material
(define-map material-token-supply
    { material-id: uint }
    { total-minted: uint }
)

;; public functions

;; Initialize the contract owner as the first authorized verifier
(map-set authorized-verifiers contract-owner true)

;; Register new construction material
(define-public (register-material
    (material-type (string-ascii 50))
    (origin (string-ascii 100))
    (quality-grade uint)
    (quantity uint))
    (let
        (
            (new-material-id (+ (var-get material-id-nonce) u1))
        )
        ;; Validate quality grade (0-100)
        (asserts! (and (>= quality-grade u0) (<= quality-grade u100)) err-invalid-quality)

        ;; Store material information
        (map-set materials
            { material-id: new-material-id }
            {
                material-type: material-type,
                origin: origin,
                quality-grade: quality-grade,
                quantity: quantity,
                manufacturer: tx-sender,
                verified: false,
                verified-by: none,
                timestamp: burn-block-height
            }
        )

        ;; Update nonce
        (var-set material-id-nonce new-material-id)
        (var-set total-materials-registered (+ (var-get total-materials-registered) u1))

        (ok new-material-id)
    )
)

;; Verify material quality (only authorized verifiers)
(define-public (verify-material (material-id uint))
    (let
        (
            (material (unwrap! (map-get? materials { material-id: material-id }) err-material-not-found))
        )
        ;; Check if caller is authorized verifier
        (asserts! (default-to false (map-get? authorized-verifiers tx-sender)) err-not-authorized)

        ;; Check if already verified
        (asserts! (not (get verified material)) err-already-verified)

        ;; Update material verification status
        (map-set materials
            { material-id: material-id }
            (merge material {
                verified: true,
                verified-by: (some tx-sender)
            })
        )

        (ok true)
    )
)

;; Mint tokens for verified materials
(define-public (mint-material-tokens (material-id uint) (amount uint))
    (let
        (
            (material (unwrap! (map-get? materials { material-id: material-id }) err-material-not-found))
            (current-supply (default-to { total-minted: u0 } (map-get? material-token-supply { material-id: material-id })))
        )
        ;; Only material manufacturer can mint
        (asserts! (is-eq tx-sender (get manufacturer material)) err-not-authorized)

        ;; Material must be verified before minting
        (asserts! (get verified material) err-not-verified)

        ;; Cannot mint more than registered quantity
        (asserts! (<= (+ (get total-minted current-supply) amount) (get quantity material)) err-insufficient-balance)

        ;; Mint tokens
        (try! (ft-mint? stonelock-token amount tx-sender))

        ;; Update material ownership
        (map-set material-ownership
            { material-id: material-id, owner: tx-sender }
            { quantity: (+ amount (default-to u0 (get quantity (map-get? material-ownership { material-id: material-id, owner: tx-sender })))) }
        )

        ;; Update total minted for this material
        (map-set material-token-supply
            { material-id: material-id }
            { total-minted: (+ (get total-minted current-supply) amount) }
        )

        (ok amount)
    )
)

;; Transfer material tokens
(define-public (transfer-tokens (amount uint) (sender principal) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender sender) err-not-authorized)
        (try! (ft-transfer? stonelock-token amount sender recipient))
        (ok true)
    )
)

;; Add authorized verifier (owner only)
(define-public (add-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-verifiers verifier true))
    )
)

;; Remove authorized verifier (owner only)
(define-public (remove-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-verifiers verifier false))
    )
)

;; read only functions

;; Get material details
(define-read-only (get-material-info (material-id uint))
    (ok (map-get? materials { material-id: material-id }))
)

;; Get material ownership
(define-read-only (get-material-ownership (material-id uint) (owner principal))
    (ok (map-get? material-ownership { material-id: material-id, owner: owner }))
)

;; Check if principal is authorized verifier
(define-read-only (is-authorized-verifier (verifier principal))
    (ok (default-to false (map-get? authorized-verifiers verifier)))
)

;; Get token balance
(define-read-only (get-balance (account principal))
    (ok (ft-get-balance stonelock-token account))
)

;; Get total token supply
(define-read-only (get-total-supply)
    (ok (ft-get-supply stonelock-token))
)

;; Get total materials registered
(define-read-only (get-total-materials)
    (ok (var-get total-materials-registered))
)

;; Get material token supply
(define-read-only (get-material-supply (material-id uint))
    (ok (map-get? material-token-supply { material-id: material-id }))
)

;; Check if material is verified
(define-read-only (is-material-verified (material-id uint))
    (let
        (
            (material (map-get? materials { material-id: material-id }))
        )
        (ok (get verified (default-to {
            material-type: "",
            origin: "",
            quality-grade: u0,
            quantity: u0,
            manufacturer: contract-owner,
            verified: false,
            verified-by: none,
            timestamp: u0
        } material)))
    )
)

;; Get quality grade classification
(define-read-only (get-quality-classification (quality-grade uint))
    (ok
        (if (>= quality-grade quality-grade-excellent)
            "Excellent"
            (if (>= quality-grade quality-grade-good)
                "Good"
                (if (>= quality-grade quality-grade-acceptable)
                    "Acceptable"
                    "Below Standard"
                )
            )
        )
    )
)

;; private functions
;;
