       IDENTIFICATION DIVISION.
       PROGRAM-ID. RISKASSESS.
      ******************************************************************
      * PROGRAM NAME: RISKASSESS                                       *
      * DESCRIPTION:  RISK ASSESSMENT AND CREDIT ANALYSIS SYSTEM       *
      *               EVALUATES CUSTOMER RISK AND CREDIT WORTHINESS    *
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
           SELECT CUSTOMER-MASTER
               ASSIGN TO "CUSTMAS"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CUST-ID
               FILE STATUS IS WS-CUST-STATUS.
           
           SELECT ACCOUNT-MASTER
               ASSIGN TO "ACCTMAS"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS ACCT-NUMBER
               FILE STATUS IS WS-ACCT-STATUS.
           
           SELECT TRANSACTION-HISTORY
               ASSIGN TO "TRANHIST"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-TRAN-STATUS.
           
           SELECT CREDIT-BUREAU-DATA
               ASSIGN TO "CREDITBUR"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-BUREAU-STATUS.
           
           SELECT RISK-SCORE-OUTPUT
               ASSIGN TO "RISKSCORE"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-SCORE-STATUS.
           
           SELECT RISK-ANALYSIS-REPORT
               ASSIGN TO "RISKRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-REPORT-STATUS.
           
           SELECT HIGH-RISK-ALERTS
               ASSIGN TO "HIGHRISK"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-ALERT-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  CUSTOMER-MASTER
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 650 CHARACTERS.
       COPY CUSTOMER-REC.
       
       FD  ACCOUNT-MASTER
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       COPY ACCOUNT-REC.
       
       FD  TRANSACTION-HISTORY
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  TRANSACTION-HISTORY-RECORD.
           05  TRAN-HIST-ACCT-NUM          PIC 9(12).
           05  TRAN-HIST-DATE              PIC 9(08).
           05  TRAN-HIST-TYPE              PIC X(02).
           05  TRAN-HIST-AMOUNT            PIC S9(11)V99 COMP-3.
           05  TRAN-HIST-BALANCE           PIC S9(11)V99 COMP-3.
           05  TRAN-HIST-DESCRIPTION       PIC X(50).
           05  TRAN-HIST-MERCHANT          PIC X(40).
           05  TRAN-HIST-CATEGORY          PIC X(20).
           05  FILLER                      PIC X(30).
       
       FD  CREDIT-BUREAU-DATA
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 300 CHARACTERS.
       01  CREDIT-BUREAU-RECORD.
           05  CB-CUSTOMER-ID              PIC 9(10).
           05  CB-BUREAU-NAME              PIC X(20).
           05  CB-REPORT-DATE              PIC 9(08).
           05  CB-CREDIT-SCORE.
               10  CB-FICO-SCORE           PIC 9(03).
               10  CB-VANTAGE-SCORE        PIC 9(03).
           05  CB-CREDIT-HISTORY.
               10  CB-OLDEST-ACCOUNT       PIC 9(08).
               10  CB-TOTAL-ACCOUNTS       PIC 9(03).
               10  CB-OPEN-ACCOUNTS        PIC 9(03).
               10  CB-CLOSED-ACCOUNTS      PIC 9(03).
           05  CB-PAYMENT-HISTORY.
               10  CB-ON-TIME-PAYMENTS     PIC 9(05).
               10  CB-LATE-30-DAYS         PIC 9(03).
               10  CB-LATE-60-DAYS         PIC 9(03).
               10  CB-LATE-90-DAYS         PIC 9(03).
               10  CB-CHARGE-OFFS          PIC 9(02).
               10  CB-COLLECTIONS          PIC 9(02).
           05  CB-CREDIT-UTILIZATION.
               10  CB-TOTAL-CREDIT-LIMIT   PIC S9(11)V99 COMP-3.
               10  CB-TOTAL-BALANCE        PIC S9(11)V99 COMP-3.
               10  CB-UTILIZATION-PCT      PIC 9(03)V99.
           05  CB-INQUIRIES.
               10  CB-HARD-INQUIRIES-6MO   PIC 9(02).
               10  CB-HARD-INQUIRIES-12MO  PIC 9(02).
           05  CB-PUBLIC-RECORDS.
               10  CB-BANKRUPTCIES         PIC 9(01).
               10  CB-TAX-LIENS            PIC 9(02).
               10  CB-JUDGMENTS            PIC 9(02).
           05  FILLER                      PIC X(100).
       
       FD  RISK-SCORE-OUTPUT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  RISK-SCORE-RECORD.
           05  RISK-CUSTOMER-ID            PIC 9(10).
           05  RISK-ASSESSMENT-DATE        PIC 9(08).
           05  RISK-OVERALL-SCORE          PIC 9(03).
           05  RISK-CATEGORY               PIC X(02).
               88  RISK-LOW                VALUE 'LO'.
               88  RISK-MEDIUM             VALUE 'ME'.
               88  RISK-HIGH               VALUE 'HI'.
               88  RISK-CRITICAL           VALUE 'CR'.
           05  RISK-COMPONENT-SCORES.
               10  RISK-CREDIT-SCORE       PIC 9(03).
               10  RISK-PAYMENT-SCORE      PIC 9(03).
               10  RISK-UTILIZATION-SCORE  PIC 9(03).
               10  RISK-HISTORY-SCORE      PIC 9(03).
               10  RISK-BEHAVIOR-SCORE     PIC 9(03).
           05  RISK-FACTORS.
               10  RISK-DELINQUENCY-FLAG   PIC X(01).
               10  RISK-BANKRUPTCY-FLAG    PIC X(01).
               10  RISK-HIGH-UTIL-FLAG     PIC X(01).
               10  RISK-RECENT-INQUIRIES   PIC X(01).
               10  RISK-NEGATIVE-BALANCE   PIC X(01).
           05  RISK-RECOMMENDED-ACTION     PIC X(02).
               88  RISK-APPROVE            VALUE 'AP'.
               88  RISK-REVIEW             VALUE 'RV'.
               88  RISK-DECLINE            VALUE 'DE'.
           05  FILLER                      PIC X(100).
       
       FD  RISK-ANALYSIS-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  RISK-ANALYSIS-LINE              PIC X(132).
       
       FD  HIGH-RISK-ALERTS
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 150 CHARACTERS.
       01  HIGH-RISK-ALERT-RECORD.
           05  ALERT-CUSTOMER-ID           PIC 9(10).
           05  ALERT-DATE                  PIC 9(08).
           05  ALERT-SEVERITY              PIC X(01).
               88  ALERT-CRITICAL          VALUE 'C'.
               88  ALERT-HIGH              VALUE 'H'.
               88  ALERT-MEDIUM            VALUE 'M'.
           05  ALERT-TYPE                  PIC X(02).
           05  ALERT-DESCRIPTION           PIC X(80).
           05  ALERT-ACTION-REQUIRED       PIC X(40).
           05  FILLER                      PIC X(10).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-CUST-STATUS              PIC X(02) VALUE SPACES.
           05  WS-ACCT-STATUS              PIC X(02) VALUE SPACES.
           05  WS-TRAN-STATUS              PIC X(02) VALUE SPACES.
           05  WS-BUREAU-STATUS            PIC X(02) VALUE SPACES.
           05  WS-SCORE-STATUS             PIC X(02) VALUE SPACES.
           05  WS-REPORT-STATUS            PIC X(02) VALUE SPACES.
           05  WS-ALERT-STATUS             PIC X(02) VALUE SPACES.
       
       01  WS-RISK-PROCESSING-COUNTERS.
           05  WS-CUSTOMERS-EVALUATED      PIC 9(09) COMP VALUE ZERO.
           05  WS-LOW-RISK-COUNT           PIC 9(09) COMP VALUE ZERO.
           05  WS-MEDIUM-RISK-COUNT        PIC 9(07) COMP VALUE ZERO.
           05  WS-HIGH-RISK-COUNT          PIC 9(07) COMP VALUE ZERO.
           05  WS-CRITICAL-RISK-COUNT      PIC 9(05) COMP VALUE ZERO.
           05  WS-ALERTS-GENERATED         PIC 9(05) COMP VALUE ZERO.
       
       01  WS-SCORE-CALCULATION-WORK.
           05  WS-RAW-CREDIT-SCORE         PIC 9(03).
           05  WS-RAW-PAYMENT-SCORE        PIC 9(03).
           05  WS-RAW-UTILIZATION-SCORE    PIC 9(03).
           05  WS-RAW-HISTORY-SCORE        PIC 9(03).
           05  WS-RAW-BEHAVIOR-SCORE       PIC 9(03).
           05  WS-WEIGHTED-TOTAL           PIC 9(05).
           05  WS-FINAL-RISK-SCORE         PIC 9(03).
       
       01  WS-SCORE-WEIGHTS.
           05  WS-CREDIT-WEIGHT            PIC 9(02) VALUE 35.
           05  WS-PAYMENT-WEIGHT           PIC 9(02) VALUE 30.
           05  WS-UTILIZATION-WEIGHT       PIC 9(02) VALUE 15.
           05  WS-HISTORY-WEIGHT           PIC 9(02) VALUE 10.
           05  WS-BEHAVIOR-WEIGHT          PIC 9(02) VALUE 10.
       
       01  WS-RISK-THRESHOLDS.
           05  WS-LOW-RISK-THRESHOLD       PIC 9(03) VALUE 700.
           05  WS-MEDIUM-RISK-THRESHOLD    PIC 9(03) VALUE 550.
           05  WS-HIGH-RISK-THRESHOLD      PIC 9(03) VALUE 400.
       
       01  WS-CREDIT-CRITERIA.
           05  WS-MIN-CREDIT-SCORE         PIC 9(03) VALUE 620.
           05  WS-MAX-UTILIZATION-PCT      PIC 9(03) VALUE 50.
           05  WS-MAX-DELINQUENCIES        PIC 9(02) VALUE 2.
           05  WS-MAX-INQUIRIES-6MO        PIC 9(02) VALUE 3.
       
       01  WS-PAYMENT-BEHAVIOR-ANALYSIS.
           05  WS-TOTAL-PAYMENTS           PIC 9(05).
           05  WS-ON-TIME-RATE             PIC 9(03)V99.
           05  WS-AVG-PAYMENT-AMOUNT       PIC S9(09)V99 COMP-3.
           05  WS-PAYMENT-CONSISTENCY      PIC 9(03).
           05  WS-MISSED-PAYMENT-COUNT     PIC 9(03).
       
       01  WS-TRANSACTION-ANALYSIS.
           05  WS-TOTAL-TRANSACTIONS       PIC 9(07).
           05  WS-AVG-TRANSACTION-AMT      PIC S9(09)V99 COMP-3.
           05  WS-MAX-TRANSACTION-AMT      PIC S9(11)V99 COMP-3.
           05  WS-UNUSUAL-TRANS-COUNT      PIC 9(05).
           05  WS-NEGATIVE-TRANS-COUNT     PIC 9(05).
       
       01  WS-ACCOUNT-METRICS.
           05  WS-TOTAL-ACCOUNT-BALANCE    PIC S9(13)V99 COMP-3.
           05  WS-TOTAL-CREDIT-LIMIT       PIC S9(13)V99 COMP-3.
           05  WS-OVERALL-UTILIZATION      PIC 9(03)V99.
           05  WS-OVERDRAFT-FREQUENCY      PIC 9(03).
           05  WS-NSF-FREQUENCY            PIC 9(03).
       
       01  WS-TREND-ANALYSIS.
           05  WS-BALANCE-TREND            PIC X(01).
               88  WS-BALANCE-INCREASING   VALUE 'I'.
               88  WS-BALANCE-DECREASING   VALUE 'D'.
               88  WS-BALANCE-STABLE       VALUE 'S'.
           05  WS-ACTIVITY-TREND           PIC X(01).
               88  WS-ACTIVITY-INCREASING  VALUE 'I'.
               88  WS-ACTIVITY-DECREASING  VALUE 'D'.
               88  WS-ACTIVITY-STABLE      VALUE 'S'.
           05  WS-RISK-TREND               PIC X(01).
               88  WS-RISK-IMPROVING       VALUE 'I'.
               88  WS-RISK-DECLINING       VALUE 'D'.
               88  WS-RISK-STABLE          VALUE 'S'.
       
       01  WS-FRAUD-INDICATORS.
           05  WS-RAPID-TRANSACTIONS       PIC X(01).
               88  WS-RAPID-TRANS-DETECTED VALUE 'Y'.
           05  WS-UNUSUAL-LOCATIONS        PIC X(01).
               88  WS-UNUSUAL-LOC-DETECTED VALUE 'Y'.
           05  WS-PATTERN-CHANGE           PIC X(01).
               88  WS-PATTERN-CHANGED      VALUE 'Y'.
           05  WS-VELOCITY-ALERT           PIC X(01).
               88  WS-VELOCITY-EXCEEDED    VALUE 'Y'.
       
       01  WS-REPORT-HEADERS.
           05  WS-RISK-HEADER1.
               10  FILLER                  PIC X(55) VALUE
                   '*** RISK ASSESSMENT ANALYSIS REPORT ***'.
               10  FILLER                  PIC X(77) VALUE SPACES.
           05  WS-RISK-HEADER2.
               10  FILLER                  PIC X(20) VALUE 'ASSESSMENT DATE: '.
               10  WS-REPORT-DATE          PIC 99/99/9999.
               10  FILLER                  PIC X(100) VALUE SPACES.
       
       01  WS-DETAIL-LINE.
           05  DL-CUST-ID                  PIC Z(9)9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-RISK-SCORE               PIC ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-RISK-CATEGORY            PIC X(08).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-CREDIT-SCORE             PIC ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-UTILIZATION              PIC ZZ9%.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-RECOMMENDATION           PIC X(08).
           05  FILLER                      PIC X(70) VALUE SPACES.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'RISKASSESS'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
           05  WS-MAX-RISK-SCORE           PIC 9(03) VALUE 850.
           05  WS-MIN-RISK-SCORE           PIC 9(03) VALUE 300.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-EVALUATE-CUSTOMERS
           PERFORM 3000-GENERATE-RISK-SCORES
           PERFORM 4000-IDENTIFY-HIGH-RISK
           PERFORM 5000-ANALYZE-TRENDS
           PERFORM 6000-GENERATE-REPORTS
           PERFORM 7000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-RISK-PROCESSING-COUNTERS
                      WS-SCORE-CALCULATION-WORK
                      WS-PAYMENT-BEHAVIOR-ANALYSIS
                      WS-TRANSACTION-ANALYSIS
                      WS-ACCOUNT-METRICS
                      WS-FRAUD-INDICATORS
           
           MOVE 'RISKASSESS' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           PERFORM 1100-OPEN-FILES
           PERFORM 1200-WRITE-REPORT-HEADERS
           .
       
       1100-OPEN-FILES.
           OPEN INPUT CUSTOMER-MASTER
           IF WS-CUST-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING CUSTOMER MASTER: ' WS-CUST-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN INPUT ACCOUNT-MASTER
           IF WS-ACCT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING ACCOUNT MASTER: ' WS-ACCT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN INPUT TRANSACTION-HISTORY
           IF WS-TRAN-STATUS NOT = '00' AND WS-TRAN-STATUS NOT = '35'
               DISPLAY 'WARNING: TRANSACTION HISTORY NOT AVAILABLE'
           END-IF
           
           OPEN INPUT CREDIT-BUREAU-DATA
           IF WS-BUREAU-STATUS NOT = '00' AND WS-BUREAU-STATUS NOT = '35'
               DISPLAY 'WARNING: CREDIT BUREAU DATA NOT AVAILABLE'
           END-IF
           
           OPEN OUTPUT RISK-SCORE-OUTPUT
                       RISK-ANALYSIS-REPORT
                       HIGH-RISK-ALERTS
           .
       
       1200-WRITE-REPORT-HEADERS.
           MOVE WS-CURRENT-DATE-TIME TO WS-REPORT-DATE
           WRITE RISK-ANALYSIS-LINE FROM WS-RISK-HEADER1
           WRITE RISK-ANALYSIS-LINE FROM WS-RISK-HEADER2
           MOVE SPACES TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           .
       
      ******************************************************************
      * CUSTOMER EVALUATION SECTION                                    *
      ******************************************************************
       2000-EVALUATE-CUSTOMERS.
           DISPLAY 'EVALUATING CUSTOMERS...'
           
           MOVE ZERO TO CUST-ID
           START CUSTOMER-MASTER KEY >= CUST-ID
           
           PERFORM 2100-READ-NEXT-CUSTOMER
           PERFORM 2200-ASSESS-CUSTOMER-RISK
               UNTIL WS-EOF
           
           DISPLAY 'CUSTOMERS EVALUATED: ' WS-CUSTOMERS-EVALUATED
           .
       
       2100-READ-NEXT-CUSTOMER.
           READ CUSTOMER-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2200-ASSESS-CUSTOMER-RISK.
           ADD 1 TO WS-CUSTOMERS-EVALUATED
           
           PERFORM 2210-GATHER-CUSTOMER-DATA
           PERFORM 2220-CALCULATE-CREDIT-COMPONENT
           PERFORM 2230-CALCULATE-PAYMENT-COMPONENT
           PERFORM 2240-CALCULATE-UTILIZATION-COMPONENT
           PERFORM 2250-CALCULATE-HISTORY-COMPONENT
           PERFORM 2260-CALCULATE-BEHAVIOR-COMPONENT
           PERFORM 2270-CALCULATE-OVERALL-RISK-SCORE
           PERFORM 2280-CATEGORIZE-RISK-LEVEL
           PERFORM 2290-GENERATE-RECOMMENDATION
           
           PERFORM 2100-READ-NEXT-CUSTOMER
           .
       
       2210-GATHER-CUSTOMER-DATA.
           INITIALIZE WS-ACCOUNT-METRICS
                      WS-PAYMENT-BEHAVIOR-ANALYSIS
                      WS-TRANSACTION-ANALYSIS
           
           MOVE CUST-ID TO CB-CUSTOMER-ID
           READ CREDIT-BUREAU-DATA
               INVALID KEY
                   DISPLAY 'NO CREDIT BUREAU DATA FOR: ' CUST-ID
                   MOVE 500 TO CB-FICO-SCORE
           END-READ
           
           PERFORM 2211-ANALYZE-CUSTOMER-ACCOUNTS
           .
       
       2211-ANALYZE-CUSTOMER-ACCOUNTS.
           MOVE ZERO TO WS-TOTAL-ACCOUNT-BALANCE
           MOVE ZERO TO WS-TOTAL-CREDIT-LIMIT
           
           MOVE CUST-ID TO ACCT-CUST-ID
           START ACCOUNT-MASTER KEY >= ACCT-CUST-ID
           
           PERFORM 2212-READ-CUSTOMER-ACCOUNT
           PERFORM 2213-ACCUMULATE-ACCOUNT-METRICS
               UNTIL WS-EOF OR ACCT-CUST-ID NOT = CUST-ID
           
           SET WS-NOT-EOF TO TRUE
           .
       
       2212-READ-CUSTOMER-ACCOUNT.
           READ ACCOUNT-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2213-ACCUMULATE-ACCOUNT-METRICS.
           ADD ACCT-CURRENT-BAL TO WS-TOTAL-ACCOUNT-BALANCE
           
           IF ACCT-CREDIT-CARD OR ACCT-LOAN
               ADD ACCT-CREDIT-LIMIT TO WS-TOTAL-CREDIT-LIMIT
           END-IF
           
           IF ACCT-OD-COUNT-MTD > ZERO
               ADD ACCT-OD-COUNT-MTD TO WS-OVERDRAFT-FREQUENCY
           END-IF
           
           IF ACCT-CURRENT-BAL < ZERO
               ADD 1 TO WS-NEGATIVE-TRANS-COUNT
           END-IF
           
           PERFORM 2212-READ-CUSTOMER-ACCOUNT
           .
       
       2220-CALCULATE-CREDIT-COMPONENT.
           MOVE CB-FICO-SCORE TO WS-RAW-CREDIT-SCORE
           
           IF CB-FICO-SCORE >= 800
               MOVE 100 TO WS-RAW-CREDIT-SCORE
           ELSE IF CB-FICO-SCORE >= 740
               MOVE 90 TO WS-RAW-CREDIT-SCORE
           ELSE IF CB-FICO-SCORE >= 670
               MOVE 75 TO WS-RAW-CREDIT-SCORE
           ELSE IF CB-FICO-SCORE >= 580
               MOVE 50 TO WS-RAW-CREDIT-SCORE
           ELSE IF CB-FICO-SCORE >= 500
               MOVE 30 TO WS-RAW-CREDIT-SCORE
           ELSE
               MOVE 10 TO WS-RAW-CREDIT-SCORE
           END-IF
           .
       
       2230-CALCULATE-PAYMENT-COMPONENT.
           IF CB-ON-TIME-PAYMENTS > ZERO
               COMPUTE WS-TOTAL-PAYMENTS = 
                   CB-ON-TIME-PAYMENTS + CB-LATE-30-DAYS +
                   CB-LATE-60-DAYS + CB-LATE-90-DAYS
               
               COMPUTE WS-ON-TIME-RATE ROUNDED = 
                   (CB-ON-TIME-PAYMENTS / WS-TOTAL-PAYMENTS) * 100
               
               IF WS-ON-TIME-RATE >= 98
                   MOVE 100 TO WS-RAW-PAYMENT-SCORE
               ELSE IF WS-ON-TIME-RATE >= 95
                   MOVE 85 TO WS-RAW-PAYMENT-SCORE
               ELSE IF WS-ON-TIME-RATE >= 90
                   MOVE 70 TO WS-RAW-PAYMENT-SCORE
               ELSE IF WS-ON-TIME-RATE >= 80
                   MOVE 50 TO WS-RAW-PAYMENT-SCORE
               ELSE
                   MOVE 25 TO WS-RAW-PAYMENT-SCORE
               END-IF
           ELSE
               MOVE 50 TO WS-RAW-PAYMENT-SCORE
           END-IF
           
           IF CB-CHARGE-OFFS > ZERO OR CB-COLLECTIONS > ZERO
               COMPUTE WS-RAW-PAYMENT-SCORE = 
                   WS-RAW-PAYMENT-SCORE * 0.5
           END-IF
           .
       
       2240-CALCULATE-UTILIZATION-COMPONENT.
           IF WS-TOTAL-CREDIT-LIMIT > ZERO
               COMPUTE WS-OVERALL-UTILIZATION ROUNDED = 
                   (WS-TOTAL-ACCOUNT-BALANCE / WS-TOTAL-CREDIT-LIMIT) 
                   * 100
               
               IF WS-OVERALL-UTILIZATION <= 10
                   MOVE 100 TO WS-RAW-UTILIZATION-SCORE
               ELSE IF WS-OVERALL-UTILIZATION <= 30
                   MOVE 85 TO WS-RAW-UTILIZATION-SCORE
               ELSE IF WS-OVERALL-UTILIZATION <= 50
                   MOVE 65 TO WS-RAW-UTILIZATION-SCORE
               ELSE IF WS-OVERALL-UTILIZATION <= 75
                   MOVE 40 TO WS-RAW-UTILIZATION-SCORE
               ELSE
                   MOVE 15 TO WS-RAW-UTILIZATION-SCORE
               END-IF
           ELSE
               MOVE 50 TO WS-RAW-UTILIZATION-SCORE
           END-IF
           .
       
       2250-CALCULATE-HISTORY-COMPONENT.
           COMPUTE WS-WORK-DATE-1 = 
               WS-CURRENT-DATE-TIME - CB-OLDEST-ACCOUNT
           
           IF WS-WORK-DATE-1 >= 100000
               MOVE 100 TO WS-RAW-HISTORY-SCORE
           ELSE IF WS-WORK-DATE-1 >= 50000
               MOVE 85 TO WS-RAW-HISTORY-SCORE
           ELSE IF WS-WORK-DATE-1 >= 30000
               MOVE 70 TO WS-RAW-HISTORY-SCORE
           ELSE IF WS-WORK-DATE-1 >= 10000
               MOVE 50 TO WS-RAW-HISTORY-SCORE
           ELSE
               MOVE 30 TO WS-RAW-HISTORY-SCORE
           END-IF
           
           IF CB-TOTAL-ACCOUNTS >= 10
               ADD 10 TO WS-RAW-HISTORY-SCORE
           END-IF
           .
       
       2260-CALCULATE-BEHAVIOR-COMPONENT.
           MOVE 100 TO WS-RAW-BEHAVIOR-SCORE
           
           IF WS-OVERDRAFT-FREQUENCY > 5
               COMPUTE WS-RAW-BEHAVIOR-SCORE = 
                   WS-RAW-BEHAVIOR-SCORE - 30
           ELSE IF WS-OVERDRAFT-FREQUENCY > 2
               COMPUTE WS-RAW-BEHAVIOR-SCORE = 
                   WS-RAW-BEHAVIOR-SCORE - 15
           END-IF
           
           IF CB-HARD-INQUIRIES-6MO > WS-MAX-INQUIRIES-6MO
               COMPUTE WS-RAW-BEHAVIOR-SCORE = 
                   WS-RAW-BEHAVIOR-SCORE - 20
           END-IF
           
           IF WS-NEGATIVE-TRANS-COUNT > ZERO
               COMPUTE WS-RAW-BEHAVIOR-SCORE = 
                   WS-RAW-BEHAVIOR-SCORE - 15
           END-IF
           
           IF CB-BANKRUPTCIES > ZERO
               MOVE 10 TO WS-RAW-BEHAVIOR-SCORE
           END-IF
           .
       
       2270-CALCULATE-OVERALL-RISK-SCORE.
           COMPUTE WS-WEIGHTED-TOTAL = 
               (WS-RAW-CREDIT-SCORE * WS-CREDIT-WEIGHT) +
               (WS-RAW-PAYMENT-SCORE * WS-PAYMENT-WEIGHT) +
               (WS-RAW-UTILIZATION-SCORE * WS-UTILIZATION-WEIGHT) +
               (WS-RAW-HISTORY-SCORE * WS-HISTORY-WEIGHT) +
               (WS-RAW-BEHAVIOR-SCORE * WS-BEHAVIOR-WEIGHT)
           
           COMPUTE WS-FINAL-RISK-SCORE ROUNDED = 
               (WS-WEIGHTED-TOTAL / 100) * 8.5 + 300
           
           IF WS-FINAL-RISK-SCORE > WS-MAX-RISK-SCORE
               MOVE WS-MAX-RISK-SCORE TO WS-FINAL-RISK-SCORE
           END-IF
           
           IF WS-FINAL-RISK-SCORE < WS-MIN-RISK-SCORE
               MOVE WS-MIN-RISK-SCORE TO WS-FINAL-RISK-SCORE
           END-IF
           .
       
       2280-CATEGORIZE-RISK-LEVEL.
           INITIALIZE RISK-SCORE-RECORD
           
           MOVE CUST-ID TO RISK-CUSTOMER-ID
           MOVE WS-CURRENT-DATE-TIME TO RISK-ASSESSMENT-DATE
           MOVE WS-FINAL-RISK-SCORE TO RISK-OVERALL-SCORE
           MOVE WS-RAW-CREDIT-SCORE TO RISK-CREDIT-SCORE
           MOVE WS-RAW-PAYMENT-SCORE TO RISK-PAYMENT-SCORE
           MOVE WS-RAW-UTILIZATION-SCORE TO RISK-UTILIZATION-SCORE
           MOVE WS-RAW-HISTORY-SCORE TO RISK-HISTORY-SCORE
           MOVE WS-RAW-BEHAVIOR-SCORE TO RISK-BEHAVIOR-SCORE
           
           EVALUATE TRUE
               WHEN WS-FINAL-RISK-SCORE >= WS-LOW-RISK-THRESHOLD
                   SET RISK-LOW TO TRUE
                   ADD 1 TO WS-LOW-RISK-COUNT
               WHEN WS-FINAL-RISK-SCORE >= WS-MEDIUM-RISK-THRESHOLD
                   SET RISK-MEDIUM TO TRUE
                   ADD 1 TO WS-MEDIUM-RISK-COUNT
               WHEN WS-FINAL-RISK-SCORE >= WS-HIGH-RISK-THRESHOLD
                   SET RISK-HIGH TO TRUE
                   ADD 1 TO WS-HIGH-RISK-COUNT
               WHEN OTHER
                   SET RISK-CRITICAL TO TRUE
                   ADD 1 TO WS-CRITICAL-RISK-COUNT
           END-EVALUATE
           
           PERFORM 2281-SET-RISK-FLAGS
           .
       
       2281-SET-RISK-FLAGS.
           IF CB-LATE-30-DAYS > WS-MAX-DELINQUENCIES OR
              CB-LATE-60-DAYS > ZERO OR
              CB-LATE-90-DAYS > ZERO
               MOVE 'Y' TO RISK-DELINQUENCY-FLAG
           ELSE
               MOVE 'N' TO RISK-DELINQUENCY-FLAG
           END-IF
           
           IF CB-BANKRUPTCIES > ZERO
               MOVE 'Y' TO RISK-BANKRUPTCY-FLAG
           ELSE
               MOVE 'N' TO RISK-BANKRUPTCY-FLAG
           END-IF
           
           IF WS-OVERALL-UTILIZATION > WS-MAX-UTILIZATION-PCT
               MOVE 'Y' TO RISK-HIGH-UTIL-FLAG
           ELSE
               MOVE 'N' TO RISK-HIGH-UTIL-FLAG
           END-IF
           
           IF CB-HARD-INQUIRIES-6MO > WS-MAX-INQUIRIES-6MO
               MOVE 'Y' TO RISK-RECENT-INQUIRIES
           ELSE
               MOVE 'N' TO RISK-RECENT-INQUIRIES
           END-IF
           
           IF WS-NEGATIVE-TRANS-COUNT > ZERO
               MOVE 'Y' TO RISK-NEGATIVE-BALANCE
           ELSE
               MOVE 'N' TO RISK-NEGATIVE-BALANCE
           END-IF
           .
       
       2290-GENERATE-RECOMMENDATION.
           EVALUATE TRUE
               WHEN WS-FINAL-RISK-SCORE >= 700 AND
                    CB-FICO-SCORE >= WS-MIN-CREDIT-SCORE AND
                    WS-OVERALL-UTILIZATION < WS-MAX-UTILIZATION-PCT
                   SET RISK-APPROVE TO TRUE
               WHEN WS-FINAL-RISK-SCORE >= 550 AND
                    CB-BANKRUPTCIES = ZERO
                   SET RISK-REVIEW TO TRUE
               WHEN OTHER
                   SET RISK-DECLINE TO TRUE
           END-EVALUATE
           
           WRITE RISK-SCORE-RECORD
           .
       
      ******************************************************************
      * RISK SCORE GENERATION                                          *
      ******************************************************************
       3000-GENERATE-RISK-SCORES.
           DISPLAY 'GENERATING RISK SCORES...'
           DISPLAY 'RISK SCORES GENERATED FOR: ' WS-CUSTOMERS-EVALUATED
           .
       
      ******************************************************************
      * HIGH RISK IDENTIFICATION                                       *
      ******************************************************************
       4000-IDENTIFY-HIGH-RISK.
           DISPLAY 'IDENTIFYING HIGH RISK CUSTOMERS...'
           
           SET WS-NOT-EOF TO TRUE
           MOVE ZERO TO CUST-ID
           START CUSTOMER-MASTER KEY >= CUST-ID
           
           PERFORM 4100-READ-NEXT-CUSTOMER-HR
           PERFORM 4200-CHECK-HIGH-RISK-CRITERIA
               UNTIL WS-EOF
           
           DISPLAY 'HIGH RISK ALERTS: ' WS-ALERTS-GENERATED
           .
       
       4100-READ-NEXT-CUSTOMER-HR.
           READ CUSTOMER-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       4200-CHECK-HIGH-RISK-CRITERIA.
           MOVE CUST-ID TO CB-CUSTOMER-ID
           READ CREDIT-BUREAU-DATA
               INVALID KEY
                   GO TO 4200-EXIT
           END-READ
           
           PERFORM 4210-CHECK-CRITICAL-FACTORS
           PERFORM 4220-CHECK-FRAUD-INDICATORS
           
       4200-EXIT.
           PERFORM 4100-READ-NEXT-CUSTOMER-HR
           .
       
       4210-CHECK-CRITICAL-FACTORS.
           IF CB-BANKRUPTCIES > ZERO
               PERFORM 4211-GENERATE-ALERT
               STRING 'BANKRUPTCY ON RECORD'
                   DELIMITED BY SIZE
                   INTO ALERT-DESCRIPTION
               SET ALERT-CRITICAL TO TRUE
               WRITE HIGH-RISK-ALERT-RECORD
               ADD 1 TO WS-ALERTS-GENERATED
           END-IF
           
           IF CB-FICO-SCORE < 500
               PERFORM 4211-GENERATE-ALERT
               STRING 'CRITICAL CREDIT SCORE: ' CB-FICO-SCORE
                   DELIMITED BY SIZE
                   INTO ALERT-DESCRIPTION
               SET ALERT-HIGH TO TRUE
               WRITE HIGH-RISK-ALERT-RECORD
               ADD 1 TO WS-ALERTS-GENERATED
           END-IF
           
           IF CB-CHARGE-OFFS > ZERO OR CB-COLLECTIONS > ZERO
               PERFORM 4211-GENERATE-ALERT
               STRING 'CHARGE-OFFS OR COLLECTIONS PRESENT'
                   DELIMITED BY SIZE
                   INTO ALERT-DESCRIPTION
               SET ALERT-HIGH TO TRUE
               WRITE HIGH-RISK-ALERT-RECORD
               ADD 1 TO WS-ALERTS-GENERATED
           END-IF
           .
       
       4211-GENERATE-ALERT.
           INITIALIZE HIGH-RISK-ALERT-RECORD
           MOVE CUST-ID TO ALERT-CUSTOMER-ID
           MOVE WS-CURRENT-DATE-TIME TO ALERT-DATE
           MOVE 'RS' TO ALERT-TYPE
           MOVE 'REVIEW ACCOUNT IMMEDIATELY' TO ALERT-ACTION-REQUIRED
           .
       
       4220-CHECK-FRAUD-INDICATORS.
           IF CB-HARD-INQUIRIES-6MO > 5
               PERFORM 4211-GENERATE-ALERT
               STRING 'EXCESSIVE CREDIT INQUIRIES: ' 
                       CB-HARD-INQUIRIES-6MO
                   DELIMITED BY SIZE
                   INTO ALERT-DESCRIPTION
               SET ALERT-MEDIUM TO TRUE
               WRITE HIGH-RISK-ALERT-RECORD
               ADD 1 TO WS-ALERTS-GENERATED
           END-IF
           .
       
      ******************************************************************
      * TREND ANALYSIS SECTION                                         *
      ******************************************************************
       5000-ANALYZE-TRENDS.
           DISPLAY 'ANALYZING RISK TRENDS...'
           
           PERFORM 5100-ANALYZE-PORTFOLIO-TRENDS
           PERFORM 5200-IDENTIFY-EMERGING-RISKS
           
           DISPLAY 'TREND ANALYSIS COMPLETE'
           .
       
       5100-ANALYZE-PORTFOLIO-TRENDS.
           DISPLAY 'ANALYZING PORTFOLIO TRENDS...'
           .
       
       5200-IDENTIFY-EMERGING-RISKS.
           DISPLAY 'IDENTIFYING EMERGING RISKS...'
           .
       
      ******************************************************************
      * REPORT GENERATION SECTION                                      *
      ******************************************************************
       6000-GENERATE-REPORTS.
           DISPLAY 'GENERATING RISK REPORTS...'
           
           PERFORM 6100-WRITE-SUMMARY-STATISTICS
           PERFORM 6200-WRITE-RISK-DISTRIBUTION
           PERFORM 6300-WRITE-HIGH-RISK-SUMMARY
           
           DISPLAY 'REPORTS GENERATED'
           .
       
       6100-WRITE-SUMMARY-STATISTICS.
           MOVE '=== RISK ASSESSMENT SUMMARY ===' 
               TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           MOVE SPACES TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           
           STRING 'TOTAL CUSTOMERS EVALUATED: ' WS-CUSTOMERS-EVALUATED
               DELIMITED BY SIZE
               INTO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           
           STRING 'LOW RISK CUSTOMERS       : ' WS-LOW-RISK-COUNT
               DELIMITED BY SIZE
               INTO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           
           STRING 'MEDIUM RISK CUSTOMERS    : ' WS-MEDIUM-RISK-COUNT
               DELIMITED BY SIZE
               INTO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           
           STRING 'HIGH RISK CUSTOMERS      : ' WS-HIGH-RISK-COUNT
               DELIMITED BY SIZE
               INTO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           
           STRING 'CRITICAL RISK CUSTOMERS  : ' WS-CRITICAL-RISK-COUNT
               DELIMITED BY SIZE
               INTO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           .
       
       6200-WRITE-RISK-DISTRIBUTION.
           MOVE SPACES TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           MOVE '=== RISK DISTRIBUTION ===' TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           MOVE SPACES TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           
           IF WS-CUSTOMERS-EVALUATED > ZERO
               COMPUTE WS-WORK-AMOUNT = 
                   (WS-LOW-RISK-COUNT / WS-CUSTOMERS-EVALUATED) * 100
               STRING 'LOW RISK     : ' WS-WORK-AMOUNT '%'
                   DELIMITED BY SIZE
                   INTO RISK-ANALYSIS-LINE
               WRITE RISK-ANALYSIS-LINE
               
               COMPUTE WS-WORK-AMOUNT = 
                   (WS-MEDIUM-RISK-COUNT / WS-CUSTOMERS-EVALUATED) * 100
               STRING 'MEDIUM RISK  : ' WS-WORK-AMOUNT '%'
                   DELIMITED BY SIZE
                   INTO RISK-ANALYSIS-LINE
               WRITE RISK-ANALYSIS-LINE
               
               COMPUTE WS-WORK-AMOUNT = 
                   (WS-HIGH-RISK-COUNT / WS-CUSTOMERS-EVALUATED) * 100
               STRING 'HIGH RISK    : ' WS-WORK-AMOUNT '%'
                   DELIMITED BY SIZE
                   INTO RISK-ANALYSIS-LINE
               WRITE RISK-ANALYSIS-LINE
               
               COMPUTE WS-WORK-AMOUNT = 
                   (WS-CRITICAL-RISK-COUNT / WS-CUSTOMERS-EVALUATED) * 100
               STRING 'CRITICAL RISK: ' WS-WORK-AMOUNT '%'
                   DELIMITED BY SIZE
                   INTO RISK-ANALYSIS-LINE
               WRITE RISK-ANALYSIS-LINE
           END-IF
           .
       
       6300-WRITE-HIGH-RISK-SUMMARY.
           MOVE SPACES TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           MOVE '=== HIGH RISK ALERTS ===' TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           MOVE SPACES TO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           
           STRING 'TOTAL ALERTS GENERATED: ' WS-ALERTS-GENERATED
               DELIMITED BY SIZE
               INTO RISK-ANALYSIS-LINE
           WRITE RISK-ANALYSIS-LINE
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       7000-FINALIZATION.
           PERFORM 7100-CLOSE-FILES
           PERFORM 7200-DISPLAY-SUMMARY
           .
       
       7100-CLOSE-FILES.
           CLOSE CUSTOMER-MASTER
                 ACCOUNT-MASTER
                 TRANSACTION-HISTORY
                 CREDIT-BUREAU-DATA
                 RISK-SCORE-OUTPUT
                 RISK-ANALYSIS-REPORT
                 HIGH-RISK-ALERTS
           .
       
       7200-DISPLAY-SUMMARY.
           DISPLAY '*** RISK ASSESSMENT COMPLETE ***'
           DISPLAY 'CUSTOMERS EVALUATED  : ' WS-CUSTOMERS-EVALUATED
           DISPLAY 'LOW RISK             : ' WS-LOW-RISK-COUNT
           DISPLAY 'MEDIUM RISK          : ' WS-MEDIUM-RISK-COUNT
           DISPLAY 'HIGH RISK            : ' WS-HIGH-RISK-COUNT
           DISPLAY 'CRITICAL RISK        : ' WS-CRITICAL-RISK-COUNT
           DISPLAY 'ALERTS GENERATED     : ' WS-ALERTS-GENERATED
           
           IF WS-CRITICAL-RISK-COUNT > 0 OR WS-HIGH-RISK-COUNT > 100
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
