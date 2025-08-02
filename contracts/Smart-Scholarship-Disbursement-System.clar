(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-STUDENT-EXISTS (err u101))
(define-constant ERR-NO-STUDENT (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-INVALID-GRADE (err u104))
(define-constant ERR-ALREADY-DISBURSED (err u105))
(define-constant ERR-APPLICATION-EXISTS (err u106))
(define-constant ERR-NO-APPLICATION (err u107))
(define-constant ERR-APPLICATION-PENDING (err u108))

(define-data-var contract-owner principal tx-sender)
(define-data-var minimum-grade uint u70)
(define-data-var disbursement-amount uint u1000)

(define-map students 
    { student-id: principal }
    {
        name: (string-ascii 50),
        institution: (string-ascii 100),
        enrolled: bool,
        current-grade: uint,
        funds-received: uint,
        last-disbursement: uint
    }
)

(define-map scholarship-funds
    { semester: uint }
    { 
        total-allocated: uint,
        total-disbursed: uint,
        active: bool
    }
)

(define-map application-queue
    { application-id: uint }
    {
        student-id: principal,
        semester: uint,
        submitted-at: uint,
        status: (string-ascii 20),
        processed-at: uint
    }
)

(define-data-var next-application-id uint u1)

(define-read-only (get-student-info (student-id principal))
    (match (map-get? students {student-id: student-id})
        success (ok success)
        (err ERR-NO-STUDENT)
    )
)

(define-read-only (get-semester-funds (semester uint))
    (match (map-get? scholarship-funds {semester: semester})
        funds funds
        {
            total-allocated: u0,
            total-disbursed: u0,
            active: false
        }
    )
)

(define-read-only (get-application-status (application-id uint))
    (match (map-get? application-queue {application-id: application-id})
        application (ok application)
        (err ERR-NO-APPLICATION)
    )
)

(define-public (register-student 
    (student-id principal) 
    (name (string-ascii 50))
    (institution (string-ascii 100)))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (is-none (map-get? students {student-id: student-id})) ERR-STUDENT-EXISTS)
        (ok (map-set students
            {student-id: student-id}
            {
                name: name,
                institution: institution,
                enrolled: true,
                current-grade: u0,
                funds-received: u0,
                last-disbursement: u0
            }
        ))
    )
)

(define-public (update-student-grade (student-id principal) (grade uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (<= grade u100) ERR-INVALID-GRADE)
        (match (map-get? students {student-id: student-id})
            student-data
            (ok (map-set students
                {student-id: student-id}
                (merge student-data {current-grade: grade})
            ))
            ERR-NO-STUDENT
        )
    )
)

(define-public (allocate-semester-funds (semester uint) (amount uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (ok (map-set scholarship-funds
            {semester: semester}
            {
                total-allocated: amount,
                total-disbursed: u0,
                active: true
            }
        ))
    )
)

(define-public (disburse-funds (student-id principal) (semester uint))
    (let (
        (student (unwrap! (map-get? students {student-id: student-id}) ERR-NO-STUDENT))
        (semester-data (unwrap! (map-get? scholarship-funds {semester: semester}) ERR-INSUFFICIENT-FUNDS))
    )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (>= (get current-grade student) (var-get minimum-grade)) ERR-INVALID-GRADE)
        (asserts! (is-eq (get last-disbursement student) u0) ERR-ALREADY-DISBURSED)
        (asserts! (>= (- (get total-allocated semester-data) (get total-disbursed semester-data)) (var-get disbursement-amount)) ERR-INSUFFICIENT-FUNDS)
        
        (map-set scholarship-funds
            {semester: semester}
            (merge semester-data {
                total-disbursed: (+ (get total-disbursed semester-data) (var-get disbursement-amount))
            })
        )
        
        (map-set students
            {student-id: student-id}
            (merge student {
                funds-received: (+ (get funds-received student) (var-get disbursement-amount)),
                last-disbursement: semester
            })
        )
        
        (ok true)
    )
)

(define-public (set-minimum-grade (new-grade uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-grade u100) ERR-INVALID-GRADE)
        (ok (var-set minimum-grade new-grade))
    )
)

(define-public (set-disbursement-amount (new-amount uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (ok (var-set disbursement-amount new-amount))
    )
)

(define-public (submit-scholarship-application (semester uint))
    (let (
        (student (unwrap! (map-get? students {student-id: tx-sender}) ERR-NO-STUDENT))
        (application-id (var-get next-application-id))
        (current-block-height (+ stacks-block-height u1))
    )
        (asserts! (get enrolled student) ERR-NOT-AUTHORIZED)
        (var-set next-application-id (+ application-id u1))
        
        (if (>= (get current-grade student) (var-get minimum-grade))
            (begin
                (map-set application-queue
                    {application-id: application-id}
                    {
                        student-id: tx-sender,
                        semester: semester,
                        submitted-at: current-block-height,
                        status: "auto-approved",
                        processed-at: current-block-height
                    }
                )
                (ok application-id)
            )
            (begin
                (map-set application-queue
                    {application-id: application-id}
                    {
                        student-id: tx-sender,
                        semester: semester,
                        submitted-at: current-block-height,
                        status: "pending",
                        processed-at: u0
                    }
                )
                (ok application-id)
            )
        )
    )
)

(define-public (process-pending-application (application-id uint) (approve bool))
    (let (
        (application (unwrap! (map-get? application-queue {application-id: application-id}) ERR-NO-APPLICATION))
        (current-block-height (+ stacks-block-height u1))
    )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status application) "pending") ERR-APPLICATION-PENDING)
        
        (ok (map-set application-queue
            {application-id: application-id}
            (merge application {
                status: (if approve "approved" "rejected"),
                processed-at: current-block-height
            })
        ))
    )
)

(define-public (disburse-from-application (application-id uint))
    (let (
        (application (unwrap! (map-get? application-queue {application-id: application-id}) ERR-NO-APPLICATION))
        (student (unwrap! (map-get? students {student-id: (get student-id application)}) ERR-NO-STUDENT))
        (semester-data (unwrap! (map-get? scholarship-funds {semester: (get semester application)}) ERR-INSUFFICIENT-FUNDS))
    )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (or (is-eq (get status application) "approved") (is-eq (get status application) "auto-approved")) ERR-APPLICATION-PENDING)
        (asserts! (>= (- (get total-allocated semester-data) (get total-disbursed semester-data)) (var-get disbursement-amount)) ERR-INSUFFICIENT-FUNDS)
        
        (map-set scholarship-funds
            {semester: (get semester application)}
            (merge semester-data {
                total-disbursed: (+ (get total-disbursed semester-data) (var-get disbursement-amount))
            })
        )
        
        (map-set students
            {student-id: (get student-id application)}
            (merge student {
                funds-received: (+ (get funds-received student) (var-get disbursement-amount)),
                last-disbursement: (get semester application)
            })
        )
        
        (map-set application-queue
            {application-id: application-id}
            (merge application {
                status: "disbursed"
            })
        )
        
        (ok true)
    )
)