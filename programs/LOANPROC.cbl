       IDENTIFICATION DIVISION.
       PROGRAM-ID. LOANPROC.
      ******************************************************************
      * PROGRAM NAME: LOANPROC                                         *
      * DESCRIPTION:  LOAN PROCESSING AND SERVICING SYSTEM             *
      *               HANDLES LOAN ORIGINATION, PAYMENT, AND SERVICING *
      * AUTHOR:       COBOL DEVELOPMENT TEAM                           *
      * DATE WRITTEN: 2025-12-09                                       *
      * VERSION:      1.0.0                                            *
      ******************************************************************
       
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-AS400.
       OBJECT-COMPUTER. IBM-AS400.
       
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOAN-MASTER-FILE
               ASSIGN TO "LOANMAS"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS LOAN-ACCOUNT-NUM
               ALTERNATE RECORD KEY IS LOAN-CUST-ID WITH DUPLICATES
               FILE STATUS IS WS-LOAN-FILE-STATUS.
           
           SELECT LOAN-PAYMENT-FILE
               ASSIGN TO "LOANPAY"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-PAYMENT-STATUS.
           
           SELECT LOAN-APPLICATION-FILE
               ASSIGN TO "LOANAPP"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-APP-STATUS.
           
           SELECT AMORTIZATION-SCHEDULE
               ASSIGN TO "AMORTSCH"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-AMORT-STATUS.
           
           SELECT DELINQUENCY-REPORT
               ASSIGN TO "DELINQRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-DELINQ-STATUS.
           
           SELECT LOAN-ACTIVITY-LOG
               ASSIGN TO "LOANLOG"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-LOG-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  LOAN-MASTER-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 800 CHARACTERS.
       01  LOAN-MASTER-RECORD.
           05  LOAN-ACCOUNT-NUM            PIC 9(12).
           05  LOAN-CUST-ID                PIC 9(10).
           05  LOAN-TYPE                   PIC X(02).
               88  LOAN-PERSONAL           VALUE 'PL'.
               88  LOAN-AUTO               VALUE 'AU'.
               88  LOAN-MORTGAGE           VALUE 'MO'.
               88  LOAN-BUSINESS           VALUE 'BU'.
               88  LOAN-STUDENT            VALUE 'ST'.
               88  LOAN-HOME-EQUITY        VALUE 'HE'.
           05  LOAN-STATUS                 PIC X(02).
               88  LOAN-ACTIVE             VALUE 'AC'.
               88  LOAN-PAID-OFF           VALUE 'PO'.
               88  LOAN-DELINQUENT         VALUE 'DL'.
               88  LOAN-DEFAULT            VALUE 'DF'.
               88  LOAN-CHARGED-OFF        VALUE 'CO'.
           05  LOAN-ORIGINATION-INFO.
               10  LOAN-ORIG-DATE.
                   15  LOAN-ORIG-YEAR      PIC 9(04).
                   15  LOAN-ORIG-MONTH     PIC 9(02).
                   15  LOAN-ORIG-DAY       PIC 9(02).
               10  LOAN-ORIG-AMOUNT        PIC S9(11)V99 COMP-3.
               10  LOAN-ORIG-TERM          PIC 9(04).
               10  LOAN-INTEREST-RATE      PIC 9(02)V9(04) COMP-3.
               10  LOAN-OFFICER-ID         PIC X(08).
               10  LOAN-BRANCH-CODE        PIC X(04).
           05  LOAN-CURRENT-INFO.
               10  LOAN-PRINCIPAL-BAL      PIC S9(11)V99 COMP-3.
               10  LOAN-INTEREST-ACCRUED   PIC S9(09)V99 COMP-3.
               10  LOAN-ESCROW-BALANCE     PIC S9(09)V99 COMP-3.
               10  LOAN-PAYMENTS-MADE      PIC 9(05).
               10  LOAN-PAYMENTS-REMAINING PIC 9(05).
               10  LOAN-MONTHS-DELINQUENT  PIC 9(03).
           05  LOAN-PAYMENT-INFO.
               10  LOAN-PAYMENT-AMOUNT     PIC S9(09)V99 COMP-3.
               10  LOAN-NEXT-DUE-DATE.
                   15  LOAN-DUE-YEAR       PIC 9(04).
                   15  LOAN-DUE-MONTH      PIC 9(02).
                   15  LOAN-DUE-DAY        PIC 9(02).
               10  LOAN-LAST-PAYMENT-DATE.
                   15  LOAN-LPAY-YEAR      PIC 9(04).
                   15  LOAN-LPAY-MONTH     PIC 9(02).
                   15  LOAN-LPAY-DAY       PIC 9(02).
               10  LOAN-LAST-PAYMENT-AMT   PIC S9(09)V99 COMP-3.
               10  LOAN-LATE-FEE-CHARGES   PIC S9(07)V99 COMP-3.
           05  LOAN-TOTALS.
               10  LOAN-TOTAL-PAID         PIC S9(11)V99 COMP-3.
               10  LOAN-TOTAL-PRINCIPAL    PIC S9(11)V99 COMP-3.
               10  LOAN-TOTAL-INTEREST     PIC S9(11)V99 COMP-3.
               10  LOAN-TOTAL-LATE-FEES    PIC S9(09)V99 COMP-3.
           05  LOAN-COLLATERAL-INFO.
               10  LOAN-COLLATERAL-TYPE    PIC X(02).
               10  LOAN-COLLATERAL-VALUE   PIC S9(11)V99 COMP-3.
               10  LOAN-COLLATERAL-DESC    PIC X(50).
               10  LOAN-LTV-RATIO          PIC 9(03)V99 COMP-3.
           05  LOAN-AUDIT-INFO.
               10  LOAN-CREATE-DATE        PIC 9(08).
               10  LOAN-CREATE-TIME        PIC 9(06).
               10  LOAN-CREATE-USER        PIC X(08).
               10  LOAN-UPDATE-DATE        PIC 9(08).
               10  LOAN-UPDATE-TIME        PIC 9(06).
               10  LOAN-UPDATE-USER        PIC X(08).
               10  LOAN-UPDATE-COUNT       PIC 9(07).
           05  FILLER                      PIC X(200).
       
       FD  LOAN-PAYMENT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  LOAN-PAYMENT-RECORD.
           05  PMT-ACCOUNT-NUM             PIC 9(12).
           05  PMT-PAYMENT-DATE            PIC 9(08).
           05  PMT-PAYMENT-AMOUNT          PIC S9(09)V99 COMP-3.
           05  PMT-PRINCIPAL-PORTION       PIC S9(09)V99 COMP-3.
           05  PMT-INTEREST-PORTION        PIC S9(09)V99 COMP-3.
           05  PMT-ESCROW-PORTION          PIC S9(09)V99 COMP-3.
           05  PMT-LATE-FEE                PIC S9(07)V99 COMP-3.
           05  PMT-PAYMENT-METHOD          PIC X(02).
               88  PMT-CHECK               VALUE 'CK'.
               88  PMT-ACH                 VALUE 'AC'.
               88  PMT-WIRE                VALUE 'WR'.
               88  PMT-CASH                VALUE 'CA'.
           05  PMT-REFERENCE-NUM           PIC X(20).
           05  PMT-CONFIRMATION-NUM        PIC X(20).
           05  PMT-PROCESSOR-ID            PIC X(08).
           05  FILLER                      PIC X(100).
       
       FD  LOAN-APPLICATION-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 600 CHARACTERS.
       01  LOAN-APPLICATION-RECORD.
           05  APP-APPLICATION-NUM         PIC 9(12).
           05  APP-CUSTOMER-ID             PIC 9(10).
           05  APP-LOAN-TYPE               PIC X(02).
           05  APP-LOAN-AMOUNT             PIC S9(11)V99 COMP-3.
           05  APP-LOAN-TERM               PIC 9(04).
           05  APP-INTEREST-RATE           PIC 9(02)V9(04) COMP-3.
           05  APP-APPLICANT-INFO.
               10  APP-ANNUAL-INCOME       PIC S9(11)V99 COMP-3.
               10  APP-MONTHLY-DEBT        PIC S9(09)V99 COMP-3.
               10  APP-CREDIT-SCORE        PIC 9(03).
               10  APP-EMPLOYMENT-YEARS    PIC 9(02).
               10  APP-EMPLOYER-NAME       PIC X(50).
           05  APP-STATUS                  PIC X(02).
               88  APP-PENDING             VALUE 'PE'.
               88  APP-APPROVED            VALUE 'AP'.
               88  APP-DENIED              VALUE 'DE'.
               88  APP-WITHDRAWN           VALUE 'WD'.
           05  APP-APPROVAL-INFO.
               10  APP-APPROVAL-DATE       PIC 9(08).
               10  APP-APPROVAL-OFFICER    PIC X(08).
               10  APP-DENIAL-REASON       PIC X(100).
           05  FILLER                      PIC X(300).
       
       FD  AMORTIZATION-SCHEDULE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 120 CHARACTERS.
       01  AMORTIZATION-RECORD.
           05  AMORT-PAYMENT-NUM           PIC 9(05).
           05  AMORT-PAYMENT-DATE          PIC 9(08).
           05  AMORT-PAYMENT-AMOUNT        PIC S9(09)V99 COMP-3.
           05  AMORT-PRINCIPAL             PIC S9(09)V99 COMP-3.
           05  AMORT-INTEREST              PIC S9(09)V99 COMP-3.
           05  AMORT-PRINCIPAL-BALANCE     PIC S9(11)V99 COMP-3.
           05  FILLER                      PIC X(60).
       
       FD  DELINQUENCY-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  DELINQUENCY-REPORT-LINE         PIC X(132).
       
       FD  LOAN-ACTIVITY-LOG
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  LOAN-LOG-RECORD.
           05  LOG-TIMESTAMP               PIC X(14).
           05  LOG-ACCOUNT-NUM             PIC 9(12).
           05  LOG-ACTIVITY-TYPE           PIC X(02).
           05  LOG-ACTIVITY-AMOUNT         PIC S9(11)V99 COMP-3.
           05  LOG-USER-ID                 PIC X(08).
           05  LOG-STATUS                  PIC X(10).
           05  LOG-MESSAGE                 PIC X(130).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-LOAN-FILE-STATUS         PIC X(02) VALUE SPACES.
           05  WS-PAYMENT-STATUS           PIC X(02) VALUE SPACES.
           05  WS-APP-STATUS-FILE          PIC X(02) VALUE SPACES.
           05  WS-AMORT-STATUS             PIC X(02) VALUE SPACES.
           05  WS-DELINQ-STATUS            PIC X(02) VALUE SPACES.
           05  WS-LOG-STATUS               PIC X(02) VALUE SPACES.
       
       01  WS-LOAN-PROCESSING-COUNTERS.
           05  WS-LOANS-PROCESSED          PIC 9(09) COMP VALUE ZERO.
           05  WS-PAYMENTS-PROCESSED       PIC 9(09) COMP VALUE ZERO.
           05  WS-APPLICATIONS-REVIEWED    PIC 9(07) COMP VALUE ZERO.
           05  WS-APPLICATIONS-APPROVED    PIC 9(07) COMP VALUE ZERO.
           05  WS-APPLICATIONS-DENIED      PIC 9(07) COMP VALUE ZERO.
           05  WS-DELINQUENT-LOANS         PIC 9(07) COMP VALUE ZERO.
           05  WS-DEFAULT-LOANS            PIC 9(05) COMP VALUE ZERO.
       
       01  WS-LOAN-TOTALS.
           05  WS-TOTAL-LOANS-OUTSTANDING  PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-PAYMENTS-RECEIVED  PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-PRINCIPAL-PAID     PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-INTEREST-PAID      PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-LATE-FEES          PIC S9(11)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-CHARGED-OFF        PIC S9(13)V99 COMP-3 VALUE ZERO.
       
       01  WS-PAYMENT-ALLOCATION-WORK.
           05  WS-PAYMENT-AMOUNT-REM       PIC S9(09)V99 COMP-3.
           05  WS-PRINCIPAL-DUE            PIC S9(09)V99 COMP-3.
           05  WS-INTEREST-DUE             PIC S9(09)V99 COMP-3.
           05  WS-ESCROW-DUE               PIC S9(09)V99 COMP-3.
           05  WS-LATE-FEE-DUE             PIC S9(07)V99 COMP-3.
       
       01  WS-INTEREST-CALCULATION.
           05  WS-DAILY-INTEREST-RATE      PIC 9(01)V9(08) COMP-3.
           05  WS-MONTHLY-INTEREST-RATE    PIC 9(01)V9(06) COMP-3.
           05  WS-DAYS-SINCE-PAYMENT       PIC 9(04).
           05  WS-INTEREST-ACCRUAL         PIC S9(09)V99 COMP-3.
       
       01  WS-AMORTIZATION-WORK.
           05  WS-MONTHLY-PAYMENT          PIC S9(09)V99 COMP-3.
           05  WS-REMAINING-BALANCE        PIC S9(11)V99 COMP-3.
           05  WS-PAYMENT-NUMBER           PIC 9(05).
           05  WS-CURRENT-PAYMENT-DATE     PIC 9(08).
       
       01  WS-CREDIT-EVALUATION.
           05  WS-DEBT-TO-INCOME-RATIO     PIC 9(03)V99 COMP-3.
           05  WS-DTI-THRESHOLD            PIC 9(03)V99 COMP-3 VALUE 43.00.
           05  WS-MIN-CREDIT-SCORE         PIC 9(03) VALUE 620.
           05  WS-EVALUATION-RESULT        PIC X(01).
               88  WS-EVAL-PASS            VALUE 'P'.
               88  WS-EVAL-FAIL            VALUE 'F'.
       
       01  WS-DELINQUENCY-CRITERIA.
           05  WS-GRACE-PERIOD-DAYS        PIC 9(03) VALUE 15.
           05  WS-DAYS-PAST-DUE            PIC 9(05).
           05  WS-DELINQUENCY-LEVEL        PIC X(02).
               88  WS-CURRENT              VALUE 'CU'.
               88  WS-30-DAYS-LATE         VALUE '30'.
               88  WS-60-DAYS-LATE         VALUE '60'.
               88  WS-90-DAYS-LATE         VALUE '90'.
               88  WS-120-PLUS-LATE        VALUE '12'.
       
       01  WS-LATE-FEE-CALCULATION.
           05  WS-LATE-FEE-RATE            PIC 9(02)V99 VALUE 05.00.
           05  WS-MIN-LATE-FEE             PIC 9(05)V99 VALUE 25.00.
           05  WS-MAX-LATE-FEE             PIC 9(05)V99 VALUE 100.00.
           05  WS-CALCULATED-LATE-FEE      PIC S9(07)V99 COMP-3.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'LOANPROC'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
           05  WS-DAYS-PER-YEAR            PIC 9(03) VALUE 365.
           05  WS-MONTHS-PER-YEAR          PIC 9(02) VALUE 12.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-PROCESS-LOAN-APPLICATIONS
           PERFORM 3000-PROCESS-LOAN-PAYMENTS
           PERFORM 4000-ACCRUE-INTEREST
           PERFORM 5000-IDENTIFY-DELINQUENCIES
           PERFORM 6000-GENERATE-REPORTS
           PERFORM 7000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-LOAN-PROCESSING-COUNTERS
                      WS-LOAN-TOTALS
           
           MOVE 'LOANPROC' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           PERFORM 1100-OPEN-FILES
           PERFORM 1200-WRITE-LOG-START
           .
       
       1100-OPEN-FILES.
           OPEN I-O LOAN-MASTER-FILE
           IF WS-LOAN-FILE-STATUS NOT = '00' AND
              WS-LOAN-FILE-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING LOAN MASTER FILE: '
                       WS-LOAN-FILE-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           IF WS-LOAN-FILE-STATUS = '35'
               CLOSE LOAN-MASTER-FILE
               OPEN OUTPUT LOAN-MASTER-FILE
               CLOSE LOAN-MASTER-FILE
               OPEN I-O LOAN-MASTER-FILE
           END-IF
           
           OPEN INPUT LOAN-PAYMENT-FILE
           IF WS-PAYMENT-STATUS NOT = '00' AND
              WS-PAYMENT-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING PAYMENT FILE: ' WS-PAYMENT-STATUS
               SET WS-WARNING TO TRUE
           END-IF
           
           OPEN INPUT LOAN-APPLICATION-FILE
           IF WS-APP-STATUS-FILE NOT = '00' AND
              WS-APP-STATUS-FILE NOT = '35'
               DISPLAY 'ERROR OPENING APPLICATION FILE: ' 
                       WS-APP-STATUS-FILE
               SET WS-WARNING TO TRUE
           END-IF
           
           OPEN OUTPUT LOAN-ACTIVITY-LOG
           IF WS-LOG-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING ACTIVITY LOG: ' WS-LOG-STATUS
               SET WS-WARNING TO TRUE
           END-IF
           
           OPEN OUTPUT DELINQUENCY-REPORT
           IF WS-DELINQ-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING DELINQUENCY REPORT: ' 
                       WS-DELINQ-STATUS
               SET WS-WARNING TO TRUE
           END-IF
           .
       
       1200-WRITE-LOG-START.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE ZERO TO LOG-ACCOUNT-NUM
           MOVE 'ST' TO LOG-ACTIVITY-TYPE
           MOVE ZERO TO LOG-ACTIVITY-AMOUNT
           MOVE 'SYSTEM' TO LOG-USER-ID
           MOVE 'SUCCESS' TO LOG-STATUS
           MOVE 'LOAN PROCESSING STARTED' TO LOG-MESSAGE
           WRITE LOAN-LOG-RECORD
           .
       
      ******************************************************************
      * LOAN APPLICATION PROCESSING                                    *
      ******************************************************************
       2000-PROCESS-LOAN-APPLICATIONS.
           IF WS-APP-STATUS-FILE = '35'
               DISPLAY 'NO LOAN APPLICATIONS TO PROCESS'
               GO TO 2000-EXIT
           END-IF
           
           DISPLAY 'PROCESSING LOAN APPLICATIONS...'
           
           PERFORM 2100-READ-APPLICATION
           PERFORM 2200-EVALUATE-APPLICATION
               UNTIL WS-EOF
           
           DISPLAY 'APPLICATION PROCESSING COMPLETE'
           DISPLAY 'APPLICATIONS REVIEWED: ' WS-APPLICATIONS-REVIEWED
           DISPLAY 'APPLICATIONS APPROVED: ' WS-APPLICATIONS-APPROVED
           DISPLAY 'APPLICATIONS DENIED  : ' WS-APPLICATIONS-DENIED
           .
       2000-EXIT.
           EXIT.
       
       2100-READ-APPLICATION.
           READ LOAN-APPLICATION-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2200-EVALUATE-APPLICATION.
           ADD 1 TO WS-APPLICATIONS-REVIEWED
           
           IF APP-PENDING
               PERFORM 2210-PERFORM-CREDIT-EVALUATION
               IF WS-EVAL-PASS
                   PERFORM 2220-APPROVE-APPLICATION
                   PERFORM 2230-CREATE-LOAN-ACCOUNT
               ELSE
                   PERFORM 2240-DENY-APPLICATION
               END-IF
           END-IF
           
           PERFORM 2100-READ-APPLICATION
           .
       
       2210-PERFORM-CREDIT-EVALUATION.
           SET WS-EVAL-PASS TO TRUE
           
           IF APP-CREDIT-SCORE < WS-MIN-CREDIT-SCORE
               SET WS-EVAL-FAIL TO TRUE
               MOVE 'INSUFFICIENT CREDIT SCORE' TO WS-ERROR-TEXT
           END-IF
           
           COMPUTE WS-DEBT-TO-INCOME-RATIO ROUNDED = 
               (APP-MONTHLY-DEBT / (APP-ANNUAL-INCOME / 12)) * 100
           
           IF WS-DEBT-TO-INCOME-RATIO > WS-DTI-THRESHOLD
               SET WS-EVAL-FAIL TO TRUE
               MOVE 'DEBT-TO-INCOME RATIO TOO HIGH' TO WS-ERROR-TEXT
           END-IF
           
           IF APP-LOAN-AMOUNT > (APP-ANNUAL-INCOME * 4)
               SET WS-EVAL-FAIL TO TRUE
               MOVE 'LOAN AMOUNT EXCEEDS INCOME LIMIT' TO WS-ERROR-TEXT
           END-IF
           .
       
       2220-APPROVE-APPLICATION.
           MOVE 'AP' TO APP-STATUS
           MOVE WS-CURRENT-DATE-TIME TO APP-APPROVAL-DATE
           MOVE 'SYSTEM' TO APP-APPROVAL-OFFICER
           ADD 1 TO WS-APPLICATIONS-APPROVED
           
           DISPLAY 'APPLICATION APPROVED: ' APP-APPLICATION-NUM
           .
       
       2230-CREATE-LOAN-ACCOUNT.
           INITIALIZE LOAN-MASTER-RECORD
           
           MOVE APP-APPLICATION-NUM TO LOAN-ACCOUNT-NUM
           MOVE APP-CUSTOMER-ID TO LOAN-CUST-ID
           MOVE APP-LOAN-TYPE TO LOAN-TYPE
           MOVE 'AC' TO LOAN-STATUS
           
           MOVE WS-CURR-YEAR TO LOAN-ORIG-YEAR
           MOVE WS-CURR-MONTH TO LOAN-ORIG-MONTH
           MOVE WS-CURR-DAY TO LOAN-ORIG-DAY
           
           MOVE APP-LOAN-AMOUNT TO LOAN-ORIG-AMOUNT
           MOVE APP-LOAN-AMOUNT TO LOAN-PRINCIPAL-BAL
           MOVE APP-LOAN-TERM TO LOAN-ORIG-TERM
           MOVE APP-INTEREST-RATE TO LOAN-INTEREST-RATE
           
           PERFORM 2231-CALCULATE-MONTHLY-PAYMENT
           MOVE WS-MONTHLY-PAYMENT TO LOAN-PAYMENT-AMOUNT
           
           MOVE ZERO TO LOAN-PAYMENTS-MADE
           MOVE APP-LOAN-TERM TO LOAN-PAYMENTS-REMAINING
           MOVE ZERO TO LOAN-MONTHS-DELINQUENT
           
           MOVE WS-CURRENT-DATE-TIME TO LOAN-CREATE-DATE
           MOVE WS-CURRENT-TIME TO LOAN-CREATE-TIME
           MOVE 'SYSTEM' TO LOAN-CREATE-USER
           MOVE 1 TO LOAN-UPDATE-COUNT
           
           WRITE LOAN-MASTER-RECORD
           IF WS-LOAN-FILE-STATUS = '00'
               PERFORM 2232-WRITE-LOG-LOAN-CREATED
           ELSE
               DISPLAY 'ERROR CREATING LOAN ACCOUNT: ' 
                       WS-LOAN-FILE-STATUS
               ADD 1 TO WS-ERROR-COUNT
           END-IF
           .
       
       2231-CALCULATE-MONTHLY-PAYMENT.
           COMPUTE WS-MONTHLY-INTEREST-RATE = 
               APP-INTEREST-RATE / 100 / WS-MONTHS-PER-YEAR
           
           IF WS-MONTHLY-INTEREST-RATE = ZERO
               COMPUTE WS-MONTHLY-PAYMENT = 
                   APP-LOAN-AMOUNT / APP-LOAN-TERM
           ELSE
               COMPUTE WS-MONTHLY-PAYMENT ROUNDED = 
                   APP-LOAN-AMOUNT * 
                   (WS-MONTHLY-INTEREST-RATE * 
                   ((1 + WS-MONTHLY-INTEREST-RATE) ** APP-LOAN-TERM)) /
                   (((1 + WS-MONTHLY-INTEREST-RATE) ** APP-LOAN-TERM) 
                   - 1)
           END-IF
           .
       
       2232-WRITE-LOG-LOAN-CREATED.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE LOAN-ACCOUNT-NUM TO LOG-ACCOUNT-NUM
           MOVE 'CR' TO LOG-ACTIVITY-TYPE
           MOVE LOAN-ORIG-AMOUNT TO LOG-ACTIVITY-AMOUNT
           MOVE 'SYSTEM' TO LOG-USER-ID
           MOVE 'SUCCESS' TO LOG-STATUS
           MOVE 'LOAN ACCOUNT CREATED' TO LOG-MESSAGE
           WRITE LOAN-LOG-RECORD
           .
       
       2240-DENY-APPLICATION.
           MOVE 'DE' TO APP-STATUS
           MOVE WS-CURRENT-DATE-TIME TO APP-APPROVAL-DATE
           MOVE 'SYSTEM' TO APP-APPROVAL-OFFICER
           MOVE WS-ERROR-TEXT TO APP-DENIAL-REASON
           ADD 1 TO WS-APPLICATIONS-DENIED
           
           DISPLAY 'APPLICATION DENIED: ' APP-APPLICATION-NUM
           .
       
      ******************************************************************
      * PAYMENT PROCESSING SECTION                                     *
      ******************************************************************
       3000-PROCESS-LOAN-PAYMENTS.
           SET WS-NOT-EOF TO TRUE
           
           IF WS-PAYMENT-STATUS = '35'
               DISPLAY 'NO PAYMENTS TO PROCESS'
               GO TO 3000-EXIT
           END-IF
           
           DISPLAY 'PROCESSING LOAN PAYMENTS...'
           
           PERFORM 3100-READ-PAYMENT
           PERFORM 3200-APPLY-PAYMENT
               UNTIL WS-EOF
           
           DISPLAY 'PAYMENT PROCESSING COMPLETE'
           DISPLAY 'PAYMENTS PROCESSED     : ' WS-PAYMENTS-PROCESSED
           DISPLAY 'TOTAL PAYMENTS RECEIVED: ' WS-TOTAL-PAYMENTS-RECEIVED
           .
       3000-EXIT.
           EXIT.
       
       3100-READ-PAYMENT.
           READ LOAN-PAYMENT-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       3200-APPLY-PAYMENT.
           ADD 1 TO WS-PAYMENTS-PROCESSED
           ADD PMT-PAYMENT-AMOUNT TO WS-TOTAL-PAYMENTS-RECEIVED
           
           MOVE PMT-ACCOUNT-NUM TO LOAN-ACCOUNT-NUM
           READ LOAN-MASTER-FILE
               INVALID KEY
                   DISPLAY 'LOAN ACCOUNT NOT FOUND: ' PMT-ACCOUNT-NUM
                   ADD 1 TO WS-ERROR-COUNT
                   GO TO 3200-EXIT
           END-READ
           
           PERFORM 3210-CALCULATE-PAYMENT-ALLOCATION
           PERFORM 3220-UPDATE-LOAN-BALANCES
           PERFORM 3230-WRITE-LOG-PAYMENT-APPLIED
           
       3200-EXIT.
           PERFORM 3100-READ-PAYMENT
           .
       
       3210-CALCULATE-PAYMENT-ALLOCATION.
           MOVE PMT-PAYMENT-AMOUNT TO WS-PAYMENT-AMOUNT-REM
           
           COMPUTE WS-INTEREST-DUE = 
               LOAN-PRINCIPAL-BAL * 
               (LOAN-INTEREST-RATE / 100 / WS-MONTHS-PER-YEAR)
           
           IF WS-PAYMENT-AMOUNT-REM >= WS-INTEREST-DUE
               MOVE WS-INTEREST-DUE TO PMT-INTEREST-PORTION
               COMPUTE WS-PAYMENT-AMOUNT-REM = 
                   WS-PAYMENT-AMOUNT-REM - WS-INTEREST-DUE
           ELSE
               MOVE WS-PAYMENT-AMOUNT-REM TO PMT-INTEREST-PORTION
               MOVE ZERO TO WS-PAYMENT-AMOUNT-REM
           END-IF
           
           IF WS-PAYMENT-AMOUNT-REM > ZERO
               IF WS-PAYMENT-AMOUNT-REM >= LOAN-PRINCIPAL-BAL
                   MOVE LOAN-PRINCIPAL-BAL TO PMT-PRINCIPAL-PORTION
                   COMPUTE WS-PAYMENT-AMOUNT-REM = 
                       WS-PAYMENT-AMOUNT-REM - LOAN-PRINCIPAL-BAL
               ELSE
                   MOVE WS-PAYMENT-AMOUNT-REM TO PMT-PRINCIPAL-PORTION
                   MOVE ZERO TO WS-PAYMENT-AMOUNT-REM
               END-IF
           ELSE
               MOVE ZERO TO PMT-PRINCIPAL-PORTION
           END-IF
           
           MOVE ZERO TO PMT-ESCROW-PORTION
           .
       
       3220-UPDATE-LOAN-BALANCES.
           COMPUTE LOAN-PRINCIPAL-BAL = 
               LOAN-PRINCIPAL-BAL - PMT-PRINCIPAL-PORTION
           
           ADD PMT-PAYMENT-AMOUNT TO LOAN-TOTAL-PAID
           ADD PMT-PRINCIPAL-PORTION TO LOAN-TOTAL-PRINCIPAL
           ADD PMT-INTEREST-PORTION TO LOAN-TOTAL-INTEREST
           
           ADD 1 TO LOAN-PAYMENTS-MADE
           SUBTRACT 1 FROM LOAN-PAYMENTS-REMAINING
           
           MOVE WS-CURR-YEAR TO LOAN-LPAY-YEAR
           MOVE WS-CURR-MONTH TO LOAN-LPAY-MONTH
           MOVE WS-CURR-DAY TO LOAN-LPAY-DAY
           MOVE PMT-PAYMENT-AMOUNT TO LOAN-LAST-PAYMENT-AMT
           
           IF LOAN-PRINCIPAL-BAL <= ZERO
               MOVE 'PO' TO LOAN-STATUS
               DISPLAY 'LOAN PAID OFF: ' LOAN-ACCOUNT-NUM
           END-IF
           
           REWRITE LOAN-MASTER-RECORD
           IF WS-LOAN-FILE-STATUS NOT = '00'
               DISPLAY 'ERROR UPDATING LOAN: ' WS-LOAN-FILE-STATUS
               ADD 1 TO WS-ERROR-COUNT
           END-IF
           .
       
       3230-WRITE-LOG-PAYMENT-APPLIED.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE LOAN-ACCOUNT-NUM TO LOG-ACCOUNT-NUM
           MOVE 'PM' TO LOG-ACTIVITY-TYPE
           MOVE PMT-PAYMENT-AMOUNT TO LOG-ACTIVITY-AMOUNT
           MOVE 'SYSTEM' TO LOG-USER-ID
           MOVE 'SUCCESS' TO LOG-STATUS
           MOVE 'PAYMENT APPLIED' TO LOG-MESSAGE
           WRITE LOAN-LOG-RECORD
           .
       
      ******************************************************************
      * INTEREST ACCRUAL SECTION                                       *
      ******************************************************************
       4000-ACCRUE-INTEREST.
           SET WS-NOT-EOF TO TRUE
           DISPLAY 'ACCRUING INTEREST...'
           
           MOVE ZERO TO LOAN-ACCOUNT-NUM
           START LOAN-MASTER-FILE KEY >= LOAN-ACCOUNT-NUM
           
           PERFORM 4100-READ-NEXT-LOAN
           PERFORM 4200-CALCULATE-INTEREST-ACCRUAL
               UNTIL WS-EOF
           
           DISPLAY 'INTEREST ACCRUAL COMPLETE'
           .
       
       4100-READ-NEXT-LOAN.
           READ LOAN-MASTER-FILE NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       4200-CALCULATE-INTEREST-ACCRUAL.
           IF LOAN-ACTIVE
               PERFORM 4210-COMPUTE-DAILY-INTEREST
               PERFORM 4220-UPDATE-ACCRUED-INTEREST
           END-IF
           
           PERFORM 4100-READ-NEXT-LOAN
           .
       
       4210-COMPUTE-DAILY-INTEREST.
           COMPUTE WS-DAILY-INTEREST-RATE = 
               LOAN-INTEREST-RATE / 100 / WS-DAYS-PER-YEAR
           
           COMPUTE WS-DAYS-SINCE-PAYMENT = 
               WS-CURRENT-DATE-TIME - LOAN-LPAY-YEAR
           
           COMPUTE WS-INTEREST-ACCRUAL ROUNDED = 
               LOAN-PRINCIPAL-BAL * WS-DAILY-INTEREST-RATE * 30
           .
       
       4220-UPDATE-ACCRUED-INTEREST.
           ADD WS-INTEREST-ACCRUAL TO LOAN-INTEREST-ACCRUED
           
           REWRITE LOAN-MASTER-RECORD
           IF WS-LOAN-FILE-STATUS NOT = '00'
               DISPLAY 'ERROR UPDATING ACCRUED INTEREST: ' 
                       WS-LOAN-FILE-STATUS
               ADD 1 TO WS-ERROR-COUNT
           END-IF
           .
       
      ******************************************************************
      * DELINQUENCY IDENTIFICATION                                     *
      ******************************************************************
       5000-IDENTIFY-DELINQUENCIES.
           SET WS-NOT-EOF TO TRUE
           DISPLAY 'IDENTIFYING DELINQUENT LOANS...'
           
           MOVE ZERO TO LOAN-ACCOUNT-NUM
           START LOAN-MASTER-FILE KEY >= LOAN-ACCOUNT-NUM
           
           PERFORM 5100-READ-NEXT-LOAN-DELINQ
           PERFORM 5200-CHECK-DELINQUENCY-STATUS
               UNTIL WS-EOF
           
           DISPLAY 'DELINQUENCY CHECK COMPLETE'
           DISPLAY 'DELINQUENT LOANS: ' WS-DELINQUENT-LOANS
           .
       
       5100-READ-NEXT-LOAN-DELINQ.
           READ LOAN-MASTER-FILE NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       5200-CHECK-DELINQUENCY-STATUS.
           IF LOAN-ACTIVE
               PERFORM 5210-CALCULATE-DAYS-PAST-DUE
               IF WS-DAYS-PAST-DUE > WS-GRACE-PERIOD-DAYS
                   PERFORM 5220-UPDATE-DELINQUENCY-STATUS
                   PERFORM 5230-ASSESS-LATE-FEE
                   ADD 1 TO WS-DELINQUENT-LOANS
               END-IF
           END-IF
           
           PERFORM 5100-READ-NEXT-LOAN-DELINQ
           .
       
       5210-CALCULATE-DAYS-PAST-DUE.
           COMPUTE WS-WORK-DATE-1 = 
               (LOAN-DUE-YEAR * 10000) +
               (LOAN-DUE-MONTH * 100) +
               LOAN-DUE-DAY
           
           COMPUTE WS-DAYS-PAST-DUE = 
               WS-CURRENT-DATE-TIME - WS-WORK-DATE-1
           
           IF WS-DAYS-PAST-DUE < ZERO
               MOVE ZERO TO WS-DAYS-PAST-DUE
           END-IF
           .
       
       5220-UPDATE-DELINQUENCY-STATUS.
           EVALUATE TRUE
               WHEN WS-DAYS-PAST-DUE >= 120
                   MOVE 'DL' TO LOAN-STATUS
                   MOVE 4 TO LOAN-MONTHS-DELINQUENT
               WHEN WS-DAYS-PAST-DUE >= 90
                   MOVE 'DL' TO LOAN-STATUS
                   MOVE 3 TO LOAN-MONTHS-DELINQUENT
               WHEN WS-DAYS-PAST-DUE >= 60
                   MOVE 'DL' TO LOAN-STATUS
                   MOVE 2 TO LOAN-MONTHS-DELINQUENT
               WHEN WS-DAYS-PAST-DUE >= 30
                   MOVE 'DL' TO LOAN-STATUS
                   MOVE 1 TO LOAN-MONTHS-DELINQUENT
           END-EVALUATE
           
           REWRITE LOAN-MASTER-RECORD
           .
       
       5230-ASSESS-LATE-FEE.
           COMPUTE WS-CALCULATED-LATE-FEE = 
               LOAN-PAYMENT-AMOUNT * (WS-LATE-FEE-RATE / 100)
           
           IF WS-CALCULATED-LATE-FEE < WS-MIN-LATE-FEE
               MOVE WS-MIN-LATE-FEE TO WS-CALCULATED-LATE-FEE
           END-IF
           
           IF WS-CALCULATED-LATE-FEE > WS-MAX-LATE-FEE
               MOVE WS-MAX-LATE-FEE TO WS-CALCULATED-LATE-FEE
           END-IF
           
           ADD WS-CALCULATED-LATE-FEE TO LOAN-LATE-FEE-CHARGES
           ADD WS-CALCULATED-LATE-FEE TO LOAN-TOTAL-LATE-FEES
           ADD WS-CALCULATED-LATE-FEE TO WS-TOTAL-LATE-FEES
           
           REWRITE LOAN-MASTER-RECORD
           .
       
      ******************************************************************
      * REPORT GENERATION                                              *
      ******************************************************************
       6000-GENERATE-REPORTS.
           DISPLAY 'GENERATING REPORTS...'
           PERFORM 6100-GENERATE-DELINQUENCY-REPORT
           DISPLAY 'REPORTS COMPLETE'
           .
       
       6100-GENERATE-DELINQUENCY-REPORT.
           WRITE DELINQUENCY-REPORT-LINE FROM WS-ERROR-REPORT-HEADER
           DISPLAY 'DELINQUENCY REPORT GENERATED'
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       7000-FINALIZATION.
           PERFORM 7100-WRITE-LOG-END
           PERFORM 7200-CLOSE-FILES
           PERFORM 7300-DISPLAY-SUMMARY
           .
       
       7100-WRITE-LOG-END.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE ZERO TO LOG-ACCOUNT-NUM
           MOVE 'EN' TO LOG-ACTIVITY-TYPE
           MOVE ZERO TO LOG-ACTIVITY-AMOUNT
           MOVE 'SYSTEM' TO LOG-USER-ID
           MOVE 'SUCCESS' TO LOG-STATUS
           MOVE 'LOAN PROCESSING COMPLETED' TO LOG-MESSAGE
           WRITE LOAN-LOG-RECORD
           .
       
       7200-CLOSE-FILES.
           CLOSE LOAN-MASTER-FILE
                 LOAN-PAYMENT-FILE
                 LOAN-APPLICATION-FILE
                 LOAN-ACTIVITY-LOG
                 DELINQUENCY-REPORT
           .
       
       7300-DISPLAY-SUMMARY.
           DISPLAY '*** LOAN PROCESSING COMPLETE ***'
           DISPLAY 'LOANS PROCESSED        : ' WS-LOANS-PROCESSED
           DISPLAY 'PAYMENTS PROCESSED     : ' WS-PAYMENTS-PROCESSED
           DISPLAY 'APPLICATIONS REVIEWED  : ' WS-APPLICATIONS-REVIEWED
           DISPLAY 'APPLICATIONS APPROVED  : ' WS-APPLICATIONS-APPROVED
           DISPLAY 'DELINQUENT LOANS       : ' WS-DELINQUENT-LOANS
           
           IF WS-ERROR-COUNT > ZERO
               MOVE 8 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
