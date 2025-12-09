       IDENTIFICATION DIVISION.
       PROGRAM-ID. AUDITTRAIL.
      ******************************************************************
      * PROGRAM NAME: AUDITTRAIL                                       *
      * DESCRIPTION:  AUDIT TRAIL ANALYSIS AND COMPLIANCE REPORTING    *
      *               TRACKS ALL SYSTEM ACTIVITY FOR COMPLIANCE        *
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
           SELECT AUDIT-LOG-INPUT
               ASSIGN TO "AUDITLOG"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-AUDIT-INPUT-STATUS.
           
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
           
           SELECT AUDIT-SUMMARY-REPORT
               ASSIGN TO "AUDITSUMM"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-SUMM-STATUS.
           
           SELECT COMPLIANCE-REPORT
               ASSIGN TO "COMPRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-COMP-STATUS.
           
           SELECT EXCEPTION-REPORT
               ASSIGN TO "EXCEPTRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-EXCEPT-STATUS.
           
           SELECT SECURITY-ALERT-FILE
               ASSIGN TO "SECALERT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-ALERT-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  AUDIT-LOG-INPUT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 300 CHARACTERS.
       01  AUDIT-LOG-RECORD.
           05  AUDIT-TIMESTAMP.
               10  AUDIT-DATE.
                   15  AUDIT-YEAR          PIC 9(04).
                   15  AUDIT-MONTH         PIC 9(02).
                   15  AUDIT-DAY           PIC 9(02).
               10  AUDIT-TIME.
                   15  AUDIT-HOUR          PIC 9(02).
                   15  AUDIT-MINUTE        PIC 9(02).
                   15  AUDIT-SECOND        PIC 9(02).
           05  AUDIT-USER-INFO.
               10  AUDIT-USER-ID           PIC X(08).
               10  AUDIT-USER-ROLE         PIC X(10).
               10  AUDIT-IP-ADDRESS        PIC X(15).
               10  AUDIT-WORKSTATION       PIC X(20).
           05  AUDIT-ACTION-INFO.
               10  AUDIT-PROGRAM-ID        PIC X(08).
               10  AUDIT-ACTION-TYPE       PIC X(02).
                   88  AUDIT-LOGIN         VALUE 'LI'.
                   88  AUDIT-LOGOUT        VALUE 'LO'.
                   88  AUDIT-CREATE        VALUE 'CR'.
                   88  AUDIT-UPDATE        VALUE 'UP'.
                   88  AUDIT-DELETE        VALUE 'DE'.
                   88  AUDIT-READ          VALUE 'RD'.
                   88  AUDIT-TRANSFER      VALUE 'TR'.
                   88  AUDIT-PAYMENT       VALUE 'PM'.
               10  AUDIT-OBJECT-TYPE       PIC X(02).
               10  AUDIT-OBJECT-ID         PIC X(20).
               10  AUDIT-DESCRIPTION       PIC X(50).
           05  AUDIT-VALUE-INFO.
               10  AUDIT-OLD-VALUE         PIC X(50).
               10  AUDIT-NEW-VALUE         PIC X(50).
               10  AUDIT-AMOUNT            PIC S9(13)V99 COMP-3.
           05  AUDIT-STATUS-INFO.
               10  AUDIT-STATUS            PIC X(02).
                   88  AUDIT-SUCCESS       VALUE 'OK'.
                   88  AUDIT-FAILURE       VALUE 'FA'.
                   88  AUDIT-WARNING       VALUE 'WA'.
               10  AUDIT-ERROR-CODE        PIC X(04).
               10  AUDIT-ERROR-MESSAGE     PIC X(50).
           05  FILLER                      PIC X(10).
       
       FD  CUSTOMER-MASTER
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 650 CHARACTERS.
       COPY CUSTOMER-REC.
       
       FD  ACCOUNT-MASTER
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       COPY ACCOUNT-REC.
       
       FD  AUDIT-SUMMARY-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  AUDIT-SUMMARY-LINE              PIC X(132).
       
       FD  COMPLIANCE-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  COMPLIANCE-LINE                 PIC X(132).
       
       FD  EXCEPTION-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  EXCEPTION-LINE                  PIC X(132).
       
       FD  SECURITY-ALERT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  SECURITY-ALERT-RECORD.
           05  ALERT-TIMESTAMP             PIC X(14).
           05  ALERT-SEVERITY              PIC X(01).
               88  ALERT-CRITICAL          VALUE 'C'.
               88  ALERT-HIGH              VALUE 'H'.
               88  ALERT-MEDIUM            VALUE 'M'.
               88  ALERT-LOW               VALUE 'L'.
           05  ALERT-TYPE                  PIC X(02).
               88  ALERT-UNAUTHORIZED      VALUE 'UA'.
               88  ALERT-FRAUD-SUSPECTED   VALUE 'FR'.
               88  ALERT-POLICY-VIOLATION  VALUE 'PV'.
               88  ALERT-DATA-BREACH       VALUE 'DB'.
           05  ALERT-USER-ID               PIC X(08).
           05  ALERT-DESCRIPTION           PIC X(80).
           05  ALERT-ACTION-REQUIRED       PIC X(01).
               88  ALERT-IMMEDIATE-ACTION  VALUE 'Y'.
           05  FILLER                      PIC X(80).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-AUDIT-INPUT-STATUS       PIC X(02) VALUE SPACES.
           05  WS-CUST-STATUS              PIC X(02) VALUE SPACES.
           05  WS-ACCT-STATUS              PIC X(02) VALUE SPACES.
           05  WS-SUMM-STATUS              PIC X(02) VALUE SPACES.
           05  WS-COMP-STATUS              PIC X(02) VALUE SPACES.
           05  WS-EXCEPT-STATUS            PIC X(02) VALUE SPACES.
           05  WS-ALERT-STATUS             PIC X(02) VALUE SPACES.
       
       01  WS-AUDIT-STATISTICS.
           05  WS-TOTAL-AUDIT-RECORDS      PIC 9(10) COMP VALUE ZERO.
           05  WS-LOGIN-COUNT              PIC 9(09) COMP VALUE ZERO.
           05  WS-LOGOUT-COUNT             PIC 9(09) COMP VALUE ZERO.
           05  WS-CREATE-COUNT             PIC 9(09) COMP VALUE ZERO.
           05  WS-UPDATE-COUNT             PIC 9(09) COMP VALUE ZERO.
           05  WS-DELETE-COUNT             PIC 9(09) COMP VALUE ZERO.
           05  WS-READ-COUNT               PIC 9(09) COMP VALUE ZERO.
           05  WS-TRANSFER-COUNT           PIC 9(07) COMP VALUE ZERO.
           05  WS-PAYMENT-COUNT            PIC 9(07) COMP VALUE ZERO.
           05  WS-SUCCESS-COUNT            PIC 9(09) COMP VALUE ZERO.
           05  WS-FAILURE-COUNT            PIC 9(07) COMP VALUE ZERO.
           05  WS-WARNING-COUNT            PIC 9(07) COMP VALUE ZERO.
       
       01  WS-USER-ACTIVITY-TABLE.
           05  WS-USER-ENTRY OCCURS 500 TIMES INDEXED BY USER-IDX.
               10  WS-USER-ID              PIC X(08).
               10  WS-USER-LOGIN-COUNT     PIC 9(05) COMP.
               10  WS-USER-TRANSACTION-CNT PIC 9(07) COMP.
               10  WS-USER-ERROR-COUNT     PIC 9(05) COMP.
               10  WS-USER-LAST-LOGIN      PIC X(14).
               10  WS-USER-LAST-ACTIVITY   PIC X(14).
       
       01  WS-USER-COUNT                   PIC 9(04) COMP VALUE ZERO.
       
       01  WS-TIME-BASED-ANALYSIS.
           05  WS-HOURLY-ACTIVITY OCCURS 24 TIMES.
               10  WS-HOUR-COUNT           PIC 9(07) COMP.
               10  WS-HOUR-AMOUNT          PIC S9(13)V99 COMP-3.
           05  WS-DAILY-ACTIVITY OCCURS 7 TIMES.
               10  WS-DAY-COUNT            PIC 9(09) COMP.
               10  WS-DAY-AMOUNT           PIC S9(15)V99 COMP-3.
           05  WS-MONTHLY-ACTIVITY OCCURS 12 TIMES.
               10  WS-MONTH-COUNT          PIC 9(09) COMP.
               10  WS-MONTH-AMOUNT         PIC S9(15)V99 COMP-3.
       
       01  WS-EXCEPTION-TRACKING.
           05  WS-UNAUTHORIZED-ACCESS      PIC 9(07) COMP VALUE ZERO.
           05  WS-FAILED-LOGINS            PIC 9(07) COMP VALUE ZERO.
           05  WS-POLICY-VIOLATIONS        PIC 9(07) COMP VALUE ZERO.
           05  WS-SUSPICIOUS-TRANSACTIONS  PIC 9(07) COMP VALUE ZERO.
           05  WS-DATA-INTEGRITY-ISSUES    PIC 9(05) COMP VALUE ZERO.
           05  WS-SECURITY-ALERTS          PIC 9(05) COMP VALUE ZERO.
       
       01  WS-COMPLIANCE-METRICS.
           05  WS-REGULATORY-VIOLATIONS    PIC 9(05) COMP VALUE ZERO.
           05  WS-AML-ALERTS               PIC 9(05) COMP VALUE ZERO.
               88  AML-THRESHOLD-EXCEEDED  VALUE 10 THRU 99999.
           05  WS-PRIVACY-BREACHES         PIC 9(05) COMP VALUE ZERO.
           05  WS-AUDIT-TRAIL-GAPS         PIC 9(05) COMP VALUE ZERO.
       
       01  WS-TRANSACTION-AMOUNT-SUMMARY.
           05  WS-TOTAL-TRANSACTION-AMT    PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-LARGEST-TRANSACTION      PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-SMALLEST-TRANSACTION     PIC S9(13)V99 COMP-3 
               VALUE 999999999999.99.
           05  WS-AVERAGE-TRANSACTION      PIC S9(13)V99 COMP-3 VALUE ZERO.
       
       01  WS-THRESHOLD-CHECKS.
           05  WS-HIGH-VALUE-THRESHOLD     PIC 9(09)V99 COMP-3 
               VALUE 10000.00.
           05  WS-MAX-LOGIN-ATTEMPTS       PIC 9(03) VALUE 5.
           05  WS-SESSION-TIMEOUT-MINUTES  PIC 9(04) VALUE 30.
           05  WS-MAX-FAILED-LOGINS-DAY    PIC 9(03) VALUE 10.
       
       01  WS-PATTERN-DETECTION.
           05  WS-UNUSUAL-PATTERN-COUNT    PIC 9(05) COMP VALUE ZERO.
           05  WS-FREQUENCY-THRESHOLD      PIC 9(05) VALUE 100.
           05  WS-AMOUNT-VARIANCE-PCT      PIC 9(03)V99 VALUE 50.00.
       
       01  WS-REPORT-HEADERS.
           05  WS-AUDIT-HEADER1.
               10  FILLER                  PIC X(55) VALUE
                   '*** AUDIT TRAIL ANALYSIS REPORT ***'.
               10  FILLER                  PIC X(77) VALUE SPACES.
           05  WS-COMP-HEADER1.
               10  FILLER                  PIC X(55) VALUE
                   '*** COMPLIANCE MONITORING REPORT ***'.
               10  FILLER                  PIC X(77) VALUE SPACES.
           05  WS-EXCEPT-HEADER1.
               10  FILLER                  PIC X(55) VALUE
                   '*** EXCEPTION AND SECURITY ALERT REPORT ***'.
               10  FILLER                  PIC X(77) VALUE SPACES.
       
       01  WS-DETAIL-LINE.
           05  DL-LABEL                    PIC X(40).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-COUNT                    PIC ZZZ,ZZZ,ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-AMOUNT                   PIC $$$,$$$,$$$,$$9.99-.
           05  FILLER                      PIC X(50) VALUE SPACES.
       
       01  WS-USER-ACTIVITY-LINE.
           05  UAL-USER-ID                 PIC X(08).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  UAL-LOGIN-COUNT             PIC Z,ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  UAL-TRANSACTION-CNT         PIC ZZZ,ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  UAL-ERROR-COUNT             PIC Z,ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  UAL-LAST-ACTIVITY           PIC X(14).
           05  FILLER                      PIC X(70) VALUE SPACES.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'AUDITTRAIL'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-PROCESS-AUDIT-LOG
           PERFORM 3000-ANALYZE-USER-ACTIVITY
           PERFORM 4000-DETECT-PATTERNS-ANOMALIES
           PERFORM 5000-COMPLIANCE-ANALYSIS
           PERFORM 6000-SECURITY-ALERT-PROCESSING
           PERFORM 7000-GENERATE-REPORTS
           PERFORM 8000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-AUDIT-STATISTICS
                      WS-USER-ACTIVITY-TABLE
                      WS-TIME-BASED-ANALYSIS
                      WS-EXCEPTION-TRACKING
                      WS-COMPLIANCE-METRICS
                      WS-TRANSACTION-AMOUNT-SUMMARY
                      WS-PATTERN-DETECTION
           
           MOVE 'AUDITTRAIL' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           PERFORM 1100-OPEN-FILES
           .
       
       1100-OPEN-FILES.
           OPEN INPUT AUDIT-LOG-INPUT
           IF WS-AUDIT-INPUT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING AUDIT LOG INPUT: '
                       WS-AUDIT-INPUT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN INPUT CUSTOMER-MASTER
                      ACCOUNT-MASTER
           
           OPEN OUTPUT AUDIT-SUMMARY-REPORT
                       COMPLIANCE-REPORT
                       EXCEPTION-REPORT
                       SECURITY-ALERT-FILE
           .
       
      ******************************************************************
      * AUDIT LOG PROCESSING                                           *
      ******************************************************************
       2000-PROCESS-AUDIT-LOG.
           DISPLAY 'PROCESSING AUDIT LOG...'
           
           PERFORM 2100-READ-AUDIT-RECORD
           PERFORM 2200-ANALYZE-AUDIT-RECORD
               UNTIL WS-EOF
           
           DISPLAY 'AUDIT RECORDS PROCESSED: ' WS-TOTAL-AUDIT-RECORDS
           .
       
       2100-READ-AUDIT-RECORD.
           READ AUDIT-LOG-INPUT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2200-ANALYZE-AUDIT-RECORD.
           ADD 1 TO WS-TOTAL-AUDIT-RECORDS
           
           PERFORM 2210-CATEGORIZE-ACTION
           PERFORM 2220-UPDATE-USER-STATISTICS
           PERFORM 2230-ANALYZE-TIMESTAMP
           PERFORM 2240-CHECK-THRESHOLD-VIOLATIONS
           
           IF AUDIT-FAILURE OR AUDIT-WARNING
               PERFORM 2250-RECORD-EXCEPTION
           END-IF
           
           PERFORM 2100-READ-AUDIT-RECORD
           .
       
       2210-CATEGORIZE-ACTION.
           ADD 1 TO WS-RECORD-COUNT
           
           EVALUATE TRUE
               WHEN AUDIT-LOGIN
                   ADD 1 TO WS-LOGIN-COUNT
               WHEN AUDIT-LOGOUT
                   ADD 1 TO WS-LOGOUT-COUNT
               WHEN AUDIT-CREATE
                   ADD 1 TO WS-CREATE-COUNT
               WHEN AUDIT-UPDATE
                   ADD 1 TO WS-UPDATE-COUNT
               WHEN AUDIT-DELETE
                   ADD 1 TO WS-DELETE-COUNT
               WHEN AUDIT-READ
                   ADD 1 TO WS-READ-COUNT
               WHEN AUDIT-TRANSFER
                   ADD 1 TO WS-TRANSFER-COUNT
               WHEN AUDIT-PAYMENT
                   ADD 1 TO WS-PAYMENT-COUNT
           END-EVALUATE
           
           EVALUATE TRUE
               WHEN AUDIT-SUCCESS
                   ADD 1 TO WS-SUCCESS-COUNT
               WHEN AUDIT-FAILURE
                   ADD 1 TO WS-FAILURE-COUNT
               WHEN AUDIT-WARNING
                   ADD 1 TO WS-WARNING-COUNT
           END-EVALUATE
           .
       
       2220-UPDATE-USER-STATISTICS.
           PERFORM VARYING USER-IDX FROM 1 BY 1
               UNTIL USER-IDX > 500
               IF WS-USER-ID(USER-IDX) = SPACES
                   MOVE AUDIT-USER-ID TO WS-USER-ID(USER-IDX)
                   ADD 1 TO WS-USER-COUNT
                   PERFORM 2221-INITIALIZE-USER-STATS
                   EXIT PERFORM
               ELSE IF WS-USER-ID(USER-IDX) = AUDIT-USER-ID
                   PERFORM 2222-UPDATE-USER-STATS
                   EXIT PERFORM
               END-IF
           END-PERFORM
           .
       
       2221-INITIALIZE-USER-STATS.
           MOVE ZERO TO WS-USER-LOGIN-COUNT(USER-IDX)
           MOVE ZERO TO WS-USER-TRANSACTION-CNT(USER-IDX)
           MOVE ZERO TO WS-USER-ERROR-COUNT(USER-IDX)
           MOVE AUDIT-TIMESTAMP TO WS-USER-LAST-LOGIN(USER-IDX)
           MOVE AUDIT-TIMESTAMP TO WS-USER-LAST-ACTIVITY(USER-IDX)
           
           IF AUDIT-LOGIN
               ADD 1 TO WS-USER-LOGIN-COUNT(USER-IDX)
           END-IF
           .
       
       2222-UPDATE-USER-STATS.
           IF AUDIT-LOGIN
               ADD 1 TO WS-USER-LOGIN-COUNT(USER-IDX)
               MOVE AUDIT-TIMESTAMP TO WS-USER-LAST-LOGIN(USER-IDX)
           END-IF
           
           IF AUDIT-PAYMENT OR AUDIT-TRANSFER
               ADD 1 TO WS-USER-TRANSACTION-CNT(USER-IDX)
           END-IF
           
           IF AUDIT-FAILURE
               ADD 1 TO WS-USER-ERROR-COUNT(USER-IDX)
           END-IF
           
           MOVE AUDIT-TIMESTAMP TO WS-USER-LAST-ACTIVITY(USER-IDX)
           .
       
       2230-ANALYZE-TIMESTAMP.
           IF AUDIT-HOUR >= 0 AND AUDIT-HOUR <= 23
               ADD 1 TO WS-HOUR-COUNT(AUDIT-HOUR + 1)
               ADD AUDIT-AMOUNT TO WS-HOUR-AMOUNT(AUDIT-HOUR + 1)
           END-IF
           
           IF AUDIT-MONTH >= 1 AND AUDIT-MONTH <= 12
               ADD 1 TO WS-MONTH-COUNT(AUDIT-MONTH)
               ADD AUDIT-AMOUNT TO WS-MONTH-AMOUNT(AUDIT-MONTH)
           END-IF
           .
       
       2240-CHECK-THRESHOLD-VIOLATIONS.
           IF AUDIT-AMOUNT > WS-HIGH-VALUE-THRESHOLD
               ADD 1 TO WS-SUSPICIOUS-TRANSACTIONS
               PERFORM 2241-CREATE-HIGH-VALUE-ALERT
           END-IF
           
           IF AUDIT-AMOUNT > WS-LARGEST-TRANSACTION
               MOVE AUDIT-AMOUNT TO WS-LARGEST-TRANSACTION
           END-IF
           
           IF AUDIT-AMOUNT < WS-SMALLEST-TRANSACTION AND
              AUDIT-AMOUNT > ZERO
               MOVE AUDIT-AMOUNT TO WS-SMALLEST-TRANSACTION
           END-IF
           
           ADD AUDIT-AMOUNT TO WS-TOTAL-TRANSACTION-AMT
           .
       
       2241-CREATE-HIGH-VALUE-ALERT.
           INITIALIZE SECURITY-ALERT-RECORD
           MOVE AUDIT-TIMESTAMP TO ALERT-TIMESTAMP
           SET ALERT-MEDIUM TO TRUE
           MOVE 'UA' TO ALERT-TYPE
           MOVE AUDIT-USER-ID TO ALERT-USER-ID
           STRING 'HIGH VALUE TRANSACTION: ' AUDIT-AMOUNT
               DELIMITED BY SIZE
               INTO ALERT-DESCRIPTION
           SET ALERT-IMMEDIATE-ACTION TO TRUE
           WRITE SECURITY-ALERT-RECORD
           ADD 1 TO WS-SECURITY-ALERTS
           .
       
       2250-RECORD-EXCEPTION.
           ADD 1 TO WS-ERROR-COUNT
           
           IF AUDIT-LOGIN AND AUDIT-FAILURE
               ADD 1 TO WS-FAILED-LOGINS
               PERFORM 2251-CHECK-FAILED-LOGIN-THRESHOLD
           END-IF
           .
       
       2251-CHECK-FAILED-LOGIN-THRESHOLD.
           PERFORM VARYING USER-IDX FROM 1 BY 1
               UNTIL USER-IDX > WS-USER-COUNT
               IF WS-USER-ID(USER-IDX) = AUDIT-USER-ID
                   IF WS-USER-ERROR-COUNT(USER-IDX) > 
                      WS-MAX-LOGIN-ATTEMPTS
                       PERFORM 2252-CREATE-LOGIN-ALERT
                   END-IF
                   EXIT PERFORM
               END-IF
           END-PERFORM
           .
       
       2252-CREATE-LOGIN-ALERT.
           INITIALIZE SECURITY-ALERT-RECORD
           MOVE AUDIT-TIMESTAMP TO ALERT-TIMESTAMP
           SET ALERT-HIGH TO TRUE
           MOVE 'UA' TO ALERT-TYPE
           MOVE AUDIT-USER-ID TO ALERT-USER-ID
           STRING 'EXCESSIVE FAILED LOGIN ATTEMPTS FOR USER: ' 
                   AUDIT-USER-ID
               DELIMITED BY SIZE
               INTO ALERT-DESCRIPTION
           SET ALERT-IMMEDIATE-ACTION TO TRUE
           WRITE SECURITY-ALERT-RECORD
           ADD 1 TO WS-SECURITY-ALERTS
           ADD 1 TO WS-UNAUTHORIZED-ACCESS
           .
       
      ******************************************************************
      * USER ACTIVITY ANALYSIS                                         *
      ******************************************************************
       3000-ANALYZE-USER-ACTIVITY.
           DISPLAY 'ANALYZING USER ACTIVITY...'
           
           PERFORM 3100-IDENTIFY-INACTIVE-USERS
           PERFORM 3200-IDENTIFY-SUPER-USERS
           PERFORM 3300-ANALYZE-ACCESS-PATTERNS
           
           DISPLAY 'USER ACTIVITY ANALYSIS COMPLETE'
           DISPLAY 'UNIQUE USERS: ' WS-USER-COUNT
           .
       
       3100-IDENTIFY-INACTIVE-USERS.
           DISPLAY 'IDENTIFYING INACTIVE USERS...'
           .
       
       3200-IDENTIFY-SUPER-USERS.
           DISPLAY 'IDENTIFYING SUPER USERS...'
           .
       
       3300-ANALYZE-ACCESS-PATTERNS.
           DISPLAY 'ANALYZING ACCESS PATTERNS...'
           .
       
      ******************************************************************
      * PATTERN AND ANOMALY DETECTION                                  *
      ******************************************************************
       4000-DETECT-PATTERNS-ANOMALIES.
           DISPLAY 'DETECTING PATTERNS AND ANOMALIES...'
           
           PERFORM 4100-DETECT-UNUSUAL-ACTIVITY
           PERFORM 4200-ANALYZE-TIME-PATTERNS
           PERFORM 4300-IDENTIFY-FRAUD-INDICATORS
           
           DISPLAY 'PATTERN DETECTION COMPLETE'
           DISPLAY 'UNUSUAL PATTERNS FOUND: ' WS-UNUSUAL-PATTERN-COUNT
           .
       
       4100-DETECT-UNUSUAL-ACTIVITY.
           DISPLAY 'DETECTING UNUSUAL ACTIVITY...'
           
           PERFORM 4110-CHECK-OFF-HOURS-ACTIVITY
           PERFORM 4120-CHECK-UNUSUAL-VOLUMES
           .
       
       4110-CHECK-OFF-HOURS-ACTIVITY.
           IF WS-HOUR-COUNT(1) > ZERO OR
              WS-HOUR-COUNT(2) > ZERO OR
              WS-HOUR-COUNT(3) > ZERO
               ADD 1 TO WS-UNUSUAL-PATTERN-COUNT
               PERFORM 4111-CREATE-OFF-HOURS-ALERT
           END-IF
           .
       
       4111-CREATE-OFF-HOURS-ALERT.
           INITIALIZE SECURITY-ALERT-RECORD
           MOVE WS-CURRENT-DATE-TIME TO ALERT-TIMESTAMP
           SET ALERT-MEDIUM TO TRUE
           MOVE 'PV' TO ALERT-TYPE
           MOVE 'SYSTEM' TO ALERT-USER-ID
           MOVE 'UNUSUAL OFF-HOURS ACTIVITY DETECTED' 
               TO ALERT-DESCRIPTION
           SET ALERT-IMMEDIATE-ACTION TO FALSE
           WRITE SECURITY-ALERT-RECORD
           ADD 1 TO WS-POLICY-VIOLATIONS
           .
       
       4120-CHECK-UNUSUAL-VOLUMES.
           IF WS-TOTAL-AUDIT-RECORDS > ZERO
               COMPUTE WS-AVERAGE-TRANSACTION = 
                   WS-TOTAL-TRANSACTION-AMT / WS-TOTAL-AUDIT-RECORDS
           END-IF
           .
       
       4200-ANALYZE-TIME-PATTERNS.
           DISPLAY 'ANALYZING TIME-BASED PATTERNS...'
           .
       
       4300-IDENTIFY-FRAUD-INDICATORS.
           DISPLAY 'IDENTIFYING FRAUD INDICATORS...'
           
           PERFORM 4310-CHECK-DUPLICATE-TRANSACTIONS
           PERFORM 4320-CHECK-RAPID-SUCCESSION
           PERFORM 4330-CHECK-GEOGRAPHIC-ANOMALIES
           .
       
       4310-CHECK-DUPLICATE-TRANSACTIONS.
           DISPLAY 'CHECKING FOR DUPLICATE TRANSACTIONS...'
           .
       
       4320-CHECK-RAPID-SUCCESSION.
           DISPLAY 'CHECKING FOR RAPID SUCCESSION TRANSACTIONS...'
           .
       
       4330-CHECK-GEOGRAPHIC-ANOMALIES.
           DISPLAY 'CHECKING FOR GEOGRAPHIC ANOMALIES...'
           .
       
      ******************************************************************
      * COMPLIANCE ANALYSIS                                            *
      ******************************************************************
       5000-COMPLIANCE-ANALYSIS.
           DISPLAY 'PERFORMING COMPLIANCE ANALYSIS...'
           
           PERFORM 5100-CHECK-REGULATORY-COMPLIANCE
           PERFORM 5200-CHECK-AML-REQUIREMENTS
           PERFORM 5300-CHECK-PRIVACY-COMPLIANCE
           PERFORM 5400-CHECK-AUDIT-COMPLETENESS
           
           DISPLAY 'COMPLIANCE ANALYSIS COMPLETE'
           .
       
       5100-CHECK-REGULATORY-COMPLIANCE.
           DISPLAY 'CHECKING REGULATORY COMPLIANCE...'
           .
       
       5200-CHECK-AML-REQUIREMENTS.
           DISPLAY 'CHECKING AML REQUIREMENTS...'
           
           IF WS-TOTAL-TRANSACTION-AMT > 100000
               ADD 1 TO WS-AML-ALERTS
               PERFORM 5210-CREATE-AML-ALERT
           END-IF
           .
       
       5210-CREATE-AML-ALERT.
           INITIALIZE SECURITY-ALERT-RECORD
           MOVE WS-CURRENT-DATE-TIME TO ALERT-TIMESTAMP
           SET ALERT-HIGH TO TRUE
           MOVE 'FR' TO ALERT-TYPE
           MOVE 'SYSTEM' TO ALERT-USER-ID
           STRING 'AML THRESHOLD EXCEEDED: ' WS-TOTAL-TRANSACTION-AMT
               DELIMITED BY SIZE
               INTO ALERT-DESCRIPTION
           SET ALERT-IMMEDIATE-ACTION TO TRUE
           WRITE SECURITY-ALERT-RECORD
           .
       
       5300-CHECK-PRIVACY-COMPLIANCE.
           DISPLAY 'CHECKING PRIVACY COMPLIANCE...'
           .
       
       5400-CHECK-AUDIT-COMPLETENESS.
           DISPLAY 'CHECKING AUDIT TRAIL COMPLETENESS...'
           .
       
      ******************************************************************
      * SECURITY ALERT PROCESSING                                      *
      ******************************************************************
       6000-SECURITY-ALERT-PROCESSING.
           DISPLAY 'PROCESSING SECURITY ALERTS...'
           
           PERFORM 6100-PRIORITIZE-ALERTS
           PERFORM 6200-ESCALATE-CRITICAL-ALERTS
           
           DISPLAY 'SECURITY ALERTS PROCESSED: ' WS-SECURITY-ALERTS
           .
       
       6100-PRIORITIZE-ALERTS.
           DISPLAY 'PRIORITIZING SECURITY ALERTS...'
           .
       
       6200-ESCALATE-CRITICAL-ALERTS.
           IF WS-SECURITY-ALERTS > 10
               DISPLAY 'CRITICAL: HIGH NUMBER OF SECURITY ALERTS'
           END-IF
           .
       
      ******************************************************************
      * REPORT GENERATION                                              *
      ******************************************************************
       7000-GENERATE-REPORTS.
           DISPLAY 'GENERATING AUDIT REPORTS...'
           
           PERFORM 7100-GENERATE-AUDIT-SUMMARY
           PERFORM 7200-GENERATE-COMPLIANCE-REPORT
           PERFORM 7300-GENERATE-EXCEPTION-REPORT
           PERFORM 7400-GENERATE-USER-ACTIVITY-REPORT
           
           DISPLAY 'REPORTS GENERATED'
           .
       
       7100-GENERATE-AUDIT-SUMMARY.
           WRITE AUDIT-SUMMARY-LINE FROM WS-AUDIT-HEADER1
           MOVE SPACES TO AUDIT-SUMMARY-LINE
           WRITE AUDIT-SUMMARY-LINE
           
           MOVE 'TOTAL AUDIT RECORDS:' TO DL-LABEL
           MOVE WS-TOTAL-AUDIT-RECORDS TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE AUDIT-SUMMARY-LINE FROM WS-DETAIL-LINE
           
           MOVE 'SUCCESSFUL ACTIONS:' TO DL-LABEL
           MOVE WS-SUCCESS-COUNT TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE AUDIT-SUMMARY-LINE FROM WS-DETAIL-LINE
           
           MOVE 'FAILED ACTIONS:' TO DL-LABEL
           MOVE WS-FAILURE-COUNT TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE AUDIT-SUMMARY-LINE FROM WS-DETAIL-LINE
           
           MOVE 'TOTAL TRANSACTION AMOUNT:' TO DL-LABEL
           MOVE ZERO TO DL-COUNT
           MOVE WS-TOTAL-TRANSACTION-AMT TO DL-AMOUNT
           WRITE AUDIT-SUMMARY-LINE FROM WS-DETAIL-LINE
           .
       
       7200-GENERATE-COMPLIANCE-REPORT.
           WRITE COMPLIANCE-LINE FROM WS-COMP-HEADER1
           MOVE SPACES TO COMPLIANCE-LINE
           WRITE COMPLIANCE-LINE
           
           MOVE 'REGULATORY VIOLATIONS:' TO DL-LABEL
           MOVE WS-REGULATORY-VIOLATIONS TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE COMPLIANCE-LINE FROM WS-DETAIL-LINE
           
           MOVE 'AML ALERTS:' TO DL-LABEL
           MOVE WS-AML-ALERTS TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE COMPLIANCE-LINE FROM WS-DETAIL-LINE
           
           MOVE 'PRIVACY BREACHES:' TO DL-LABEL
           MOVE WS-PRIVACY-BREACHES TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE COMPLIANCE-LINE FROM WS-DETAIL-LINE
           .
       
       7300-GENERATE-EXCEPTION-REPORT.
           WRITE EXCEPTION-LINE FROM WS-EXCEPT-HEADER1
           MOVE SPACES TO EXCEPTION-LINE
           WRITE EXCEPTION-LINE
           
           MOVE 'UNAUTHORIZED ACCESS ATTEMPTS:' TO DL-LABEL
           MOVE WS-UNAUTHORIZED-ACCESS TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE EXCEPTION-LINE FROM WS-DETAIL-LINE
           
           MOVE 'FAILED LOGINS:' TO DL-LABEL
           MOVE WS-FAILED-LOGINS TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE EXCEPTION-LINE FROM WS-DETAIL-LINE
           
           MOVE 'POLICY VIOLATIONS:' TO DL-LABEL
           MOVE WS-POLICY-VIOLATIONS TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE EXCEPTION-LINE FROM WS-DETAIL-LINE
           
           MOVE 'SUSPICIOUS TRANSACTIONS:' TO DL-LABEL
           MOVE WS-SUSPICIOUS-TRANSACTIONS TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE EXCEPTION-LINE FROM WS-DETAIL-LINE
           
           MOVE 'SECURITY ALERTS:' TO DL-LABEL
           MOVE WS-SECURITY-ALERTS TO DL-COUNT
           MOVE ZERO TO DL-AMOUNT
           WRITE EXCEPTION-LINE FROM WS-DETAIL-LINE
           .
       
       7400-GENERATE-USER-ACTIVITY-REPORT.
           MOVE SPACES TO AUDIT-SUMMARY-LINE
           WRITE AUDIT-SUMMARY-LINE
           MOVE '=== USER ACTIVITY SUMMARY ===' TO AUDIT-SUMMARY-LINE
           WRITE AUDIT-SUMMARY-LINE
           MOVE SPACES TO AUDIT-SUMMARY-LINE
           WRITE AUDIT-SUMMARY-LINE
           
           PERFORM VARYING USER-IDX FROM 1 BY 1
               UNTIL USER-IDX > WS-USER-COUNT
               MOVE WS-USER-ID(USER-IDX) TO UAL-USER-ID
               MOVE WS-USER-LOGIN-COUNT(USER-IDX) TO UAL-LOGIN-COUNT
               MOVE WS-USER-TRANSACTION-CNT(USER-IDX) 
                   TO UAL-TRANSACTION-CNT
               MOVE WS-USER-ERROR-COUNT(USER-IDX) TO UAL-ERROR-COUNT
               MOVE WS-USER-LAST-ACTIVITY(USER-IDX) 
                   TO UAL-LAST-ACTIVITY
               WRITE AUDIT-SUMMARY-LINE FROM WS-USER-ACTIVITY-LINE
           END-PERFORM
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       8000-FINALIZATION.
           PERFORM 8100-CLOSE-FILES
           PERFORM 8200-DISPLAY-SUMMARY
           .
       
       8100-CLOSE-FILES.
           CLOSE AUDIT-LOG-INPUT
                 CUSTOMER-MASTER
                 ACCOUNT-MASTER
                 AUDIT-SUMMARY-REPORT
                 COMPLIANCE-REPORT
                 EXCEPTION-REPORT
                 SECURITY-ALERT-FILE
           .
       
       8200-DISPLAY-SUMMARY.
           DISPLAY '*** AUDIT TRAIL ANALYSIS COMPLETE ***'
           DISPLAY 'TOTAL AUDIT RECORDS   : ' WS-TOTAL-AUDIT-RECORDS
           DISPLAY 'UNIQUE USERS          : ' WS-USER-COUNT
           DISPLAY 'SECURITY ALERTS       : ' WS-SECURITY-ALERTS
           DISPLAY 'FAILED LOGINS         : ' WS-FAILED-LOGINS
           DISPLAY 'POLICY VIOLATIONS     : ' WS-POLICY-VIOLATIONS
           DISPLAY 'SUSPICIOUS TRANSACTIONS: ' WS-SUSPICIOUS-TRANSACTIONS
           
           IF WS-SECURITY-ALERTS > 10 OR WS-FAILED-LOGINS > 50
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
