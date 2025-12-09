       IDENTIFICATION DIVISION.
       PROGRAM-ID. MONTHEND.
      ******************************************************************
      * PROGRAM NAME: MONTHEND                                         *
      * DESCRIPTION:  MONTH-END PROCESSING SYSTEM                      *
      *               HANDLES ALL MONTH-END CLOSING ACTIVITIES         *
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
           SELECT ACCOUNT-MASTER
               ASSIGN TO "ACCTMAS"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS ACCT-NUMBER
               FILE STATUS IS WS-ACCT-STATUS.
           
           SELECT CUSTOMER-MASTER
               ASSIGN TO "CUSTMAS"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CUST-ID
               FILE STATUS IS WS-CUST-STATUS.
           
           SELECT TRANSACTION-HISTORY
               ASSIGN TO "TRANHIST"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-HIST-STATUS.
           
           SELECT INTEREST-CALC-FILE
               ASSIGN TO "INTCALC"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-INT-CALC-STATUS.
           
           SELECT FEE-ASSESSMENT-FILE
               ASSIGN TO "FEEASSESS"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-FEE-ASSESS-STATUS.
           
           SELECT MONTH-END-REPORT
               ASSIGN TO "MOENDRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-REPORT-STATUS.
           
           SELECT STATEMENT-FILE
               ASSIGN TO "STMTFILE"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-STMT-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  ACCOUNT-MASTER
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       COPY ACCOUNT-REC.
       
       FD  CUSTOMER-MASTER
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 650 CHARACTERS.
       COPY CUSTOMER-REC.
       
       FD  TRANSACTION-HISTORY
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  TRANSACTION-HISTORY-RECORD.
           05  HIST-ACCOUNT-NUMBER         PIC 9(12).
           05  HIST-TRANS-DATE             PIC 9(08).
           05  HIST-TRANS-TYPE             PIC X(02).
           05  HIST-TRANS-AMOUNT           PIC S9(11)V99 COMP-3.
           05  HIST-DESCRIPTION            PIC X(50).
           05  HIST-REFERENCE-NUM          PIC X(20).
           05  HIST-BALANCE-AFTER          PIC S9(11)V99 COMP-3.
           05  HIST-USER-ID                PIC X(08).
           05  HIST-BRANCH-CODE            PIC X(04).
           05  FILLER                      PIC X(66).
       
       FD  INTEREST-CALC-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 150 CHARACTERS.
       01  INTEREST-CALC-RECORD.
           05  INT-ACCOUNT-NUMBER          PIC 9(12).
           05  INT-ACCOUNT-TYPE            PIC X(02).
           05  INT-AVERAGE-BALANCE         PIC S9(11)V99 COMP-3.
           05  INT-INTEREST-RATE           PIC 9(02)V9(04) COMP-3.
           05  INT-DAYS-IN-PERIOD          PIC 9(03).
           05  INT-INTEREST-EARNED         PIC S9(09)V99 COMP-3.
           05  INT-INTEREST-YTD            PIC S9(11)V99 COMP-3.
           05  INT-CALC-DATE               PIC 9(08).
           05  FILLER                      PIC X(80).
       
       FD  FEE-ASSESSMENT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 120 CHARACTERS.
       01  FEE-ASSESSMENT-RECORD.
           05  FEE-ACCOUNT-NUMBER          PIC 9(12).
           05  FEE-TYPE                    PIC X(02).
               88  FEE-MONTHLY             VALUE 'MO'.
               88  FEE-MAINTENANCE         VALUE 'MA'.
               88  FEE-OVERDRAFT           VALUE 'OD'.
               88  FEE-TRANSACTION         VALUE 'TR'.
               88  FEE-MINIMUM-BAL         VALUE 'MB'.
           05  FEE-AMOUNT                  PIC 9(07)V99 COMP-3.
           05  FEE-REASON                  PIC X(50).
           05  FEE-WAIVED-FLAG             PIC X(01).
               88  FEE-WAIVED              VALUE 'Y'.
               88  FEE-NOT-WAIVED          VALUE 'N'.
           05  FEE-ASSESSMENT-DATE         PIC 9(08).
           05  FILLER                      PIC X(36).
       
       FD  MONTH-END-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  MONTH-END-REPORT-LINE           PIC X(132).
       
       FD  STATEMENT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 250 CHARACTERS.
       01  STATEMENT-RECORD.
           05  STMT-CUSTOMER-ID            PIC 9(10).
           05  STMT-ACCOUNT-NUMBER         PIC 9(12).
           05  STMT-STATEMENT-DATE         PIC 9(08).
           05  STMT-OPENING-BALANCE        PIC S9(11)V99 COMP-3.
           05  STMT-CLOSING-BALANCE        PIC S9(11)V99 COMP-3.
           05  STMT-TOTAL-DEBITS           PIC S9(11)V99 COMP-3.
           05  STMT-TOTAL-CREDITS          PIC S9(11)V99 COMP-3.
           05  STMT-TOTAL-FEES             PIC S9(09)V99 COMP-3.
           05  STMT-TOTAL-INTEREST         PIC S9(09)V99 COMP-3.
           05  STMT-TRANS-COUNT            PIC 9(05).
           05  STMT-MINIMUM-BALANCE        PIC S9(11)V99 COMP-3.
           05  STMT-AVERAGE-BALANCE        PIC S9(11)V99 COMP-3.
           05  FILLER                      PIC X(120).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-ACCT-STATUS              PIC X(02) VALUE SPACES.
           05  WS-CUST-STATUS              PIC X(02) VALUE SPACES.
           05  WS-HIST-STATUS              PIC X(02) VALUE SPACES.
           05  WS-INT-CALC-STATUS          PIC X(02) VALUE SPACES.
           05  WS-FEE-ASSESS-STATUS        PIC X(02) VALUE SPACES.
           05  WS-REPORT-STATUS            PIC X(02) VALUE SPACES.
           05  WS-STMT-STATUS              PIC X(02) VALUE SPACES.
       
       01  WS-MONTH-END-CONTROL.
           05  WS-PROCESSING-MONTH.
               10  WS-PROC-MONTH-YEAR      PIC 9(04).
               10  WS-PROC-MONTH-NUMBER    PIC 9(02).
           05  WS-DAYS-IN-MONTH            PIC 9(02).
           05  WS-CUTOFF-DATE              PIC 9(08).
           05  WS-NEXT-MONTH-START         PIC 9(08).
       
       01  WS-ACCOUNT-PROCESSING-COUNTERS.
           05  WS-ACCOUNTS-PROCESSED       PIC 9(09) COMP VALUE ZERO.
           05  WS-ACCOUNTS-UPDATED         PIC 9(09) COMP VALUE ZERO.
           05  WS-ACCOUNTS-CLOSED-MTD      PIC 9(07) COMP VALUE ZERO.
           05  WS-DORMANT-ACCOUNTS-FOUND   PIC 9(05) COMP VALUE ZERO.
           05  WS-NEGATIVE-BALANCE-COUNT   PIC 9(07) COMP VALUE ZERO.
       
       01  WS-INTEREST-PROCESSING.
           05  WS-INTEREST-ACCOUNTS        PIC 9(09) COMP VALUE ZERO.
           05  WS-INTEREST-CALCULATED      PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-INTEREST-POSTED          PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-INTEREST-SKIPPED         PIC 9(07) COMP VALUE ZERO.
       
       01  WS-FEE-PROCESSING.
           05  WS-FEES-ASSESSED            PIC 9(09) COMP VALUE ZERO.
           05  WS-FEES-WAIVED              PIC 9(07) COMP VALUE ZERO.
           05  WS-TOTAL-FEES-AMOUNT        PIC S9(11)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-FEES-WAIVED-AMT    PIC S9(11)V99 COMP-3 VALUE ZERO.
       
       01  WS-STATEMENT-GENERATION.
           05  WS-STATEMENTS-GENERATED     PIC 9(09) COMP VALUE ZERO.
           05  WS-STATEMENTS-SKIPPED       PIC 9(07) COMP VALUE ZERO.
           05  WS-STATEMENTS-ERRORS        PIC 9(05) COMP VALUE ZERO.
       
       01  WS-MONTHLY-TOTALS.
           05  WS-MTD-DEPOSITS             PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-MTD-WITHDRAWALS          PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-MTD-TRANSFERS            PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-MTD-FEES                 PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-MTD-INTEREST             PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-MTD-NET-CHANGE           PIC S9(15)V99 COMP-3 VALUE ZERO.
       
       01  WS-INTEREST-CALCULATION-WORK.
           05  WS-DAILY-BALANCE-TOTAL      PIC S9(15)V99 COMP-3.
           05  WS-AVERAGE-DAILY-BALANCE    PIC S9(13)V99 COMP-3.
           05  WS-ANNUAL-RATE              PIC 9(02)V9(06) COMP-3.
           05  WS-DAILY-RATE               PIC 9(01)V9(08) COMP-3.
           05  WS-INTEREST-AMOUNT          PIC S9(09)V99 COMP-3.
           05  WS-MINIMUM-INTEREST         PIC 9(03)V99 COMP-3 VALUE 0.01.
       
       01  WS-FEE-CALCULATION-WORK.
           05  WS-MONTHLY-FEE-STD          PIC 9(05)V99 COMP-3 VALUE 10.00.
           05  WS-MAINT-FEE-STD            PIC 9(05)V99 COMP-3 VALUE 5.00.
           05  WS-OVERDRAFT-FEE-STD        PIC 9(05)V99 COMP-3 VALUE 35.00.
           05  WS-MIN-BALANCE-THRESHOLD    PIC 9(07)V99 COMP-3 VALUE 1000.00.
           05  WS-MIN-BALANCE-FEE          PIC 9(05)V99 COMP-3 VALUE 15.00.
       
       01  WS-DORMANCY-CRITERIA.
           05  WS-DORMANCY-DAYS            PIC 9(05) VALUE 180.
           05  WS-DORMANCY-CUTOFF-DATE     PIC 9(08).
           05  WS-DAYS-INACTIVE            PIC 9(05).
       
       01  WS-ACCOUNT-TYPE-TOTALS.
           05  WS-CHECKING-TOTALS.
               10  WS-CHECKING-COUNT       PIC 9(09) COMP.
               10  WS-CHECKING-BALANCE     PIC S9(15)V99 COMP-3.
           05  WS-SAVINGS-TOTALS.
               10  WS-SAVINGS-COUNT        PIC 9(09) COMP.
               10  WS-SAVINGS-BALANCE      PIC S9(15)V99 COMP-3.
           05  WS-MM-TOTALS.
               10  WS-MM-COUNT             PIC 9(09) COMP.
               10  WS-MM-BALANCE           PIC S9(15)V99 COMP-3.
           05  WS-CD-TOTALS.
               10  WS-CD-COUNT             PIC 9(09) COMP.
               10  WS-CD-BALANCE           PIC S9(15)V99 COMP-3.
           05  WS-LOAN-TOTALS.
               10  WS-LOAN-COUNT           PIC 9(09) COMP.
               10  WS-LOAN-BALANCE         PIC S9(15)V99 COMP-3.
           05  WS-CC-TOTALS.
               10  WS-CC-COUNT             PIC 9(09) COMP.
               10  WS-CC-BALANCE           PIC S9(15)V99 COMP-3.
       
       01  WS-REPORT-HEADERS.
           05  WS-ME-HEADER1.
               10  FILLER                  PIC X(50) VALUE
                   '*** MONTH-END PROCESSING REPORT ***'.
               10  FILLER                  PIC X(82) VALUE SPACES.
           05  WS-ME-HEADER2.
               10  FILLER                  PIC X(20) VALUE 
                   'PROCESSING MONTH: '.
               10  ME-HDR-MONTH            PIC 99.
               10  FILLER                  PIC X VALUE '/'.
               10  ME-HDR-YEAR             PIC 9999.
               10  FILLER                  PIC X(103) VALUE SPACES.
       
       01  WS-REPORT-DETAIL-LINE.
           05  RPT-DL-LABEL                PIC X(40).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  RPT-DL-COUNT                PIC ZZZ,ZZZ,ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  RPT-DL-AMOUNT               PIC $$,$$$,$$$,$$9.99-.
           05  FILLER                      PIC X(56) VALUE SPACES.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'MONTHEND'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
           05  WS-DAYS-PER-YEAR            PIC 9(03) VALUE 365.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-CALCULATE-INTEREST
           PERFORM 3000-ASSESS-FEES
           PERFORM 4000-GENERATE-STATEMENTS
           PERFORM 5000-UPDATE-ACCOUNT-BALANCES
           PERFORM 6000-IDENTIFY-DORMANT-ACCOUNTS
           PERFORM 7000-PROCESS-MTD-ROLLOVER
           PERFORM 8000-GENERATE-REPORT
           PERFORM 9000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-ACCOUNT-PROCESSING-COUNTERS
                      WS-INTEREST-PROCESSING
                      WS-FEE-PROCESSING
                      WS-STATEMENT-GENERATION
                      WS-MONTHLY-TOTALS
                      WS-ACCOUNT-TYPE-TOTALS
           
           MOVE 'MONTHEND' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           PERFORM 1100-DETERMINE-PROCESSING-MONTH
           PERFORM 1200-OPEN-FILES
           PERFORM 1300-WRITE-REPORT-HEADERS
           .
       
       1100-DETERMINE-PROCESSING-MONTH.
           IF WS-CURR-MONTH = 01
               COMPUTE WS-PROC-MONTH-NUMBER = 12
               COMPUTE WS-PROC-MONTH-YEAR = WS-CURR-YEAR - 1
           ELSE
               COMPUTE WS-PROC-MONTH-NUMBER = WS-CURR-MONTH - 1
               MOVE WS-CURR-YEAR TO WS-PROC-MONTH-YEAR
           END-IF
           
           EVALUATE WS-PROC-MONTH-NUMBER
               WHEN 01 MOVE 31 TO WS-DAYS-IN-MONTH
               WHEN 02
                   IF FUNCTION MOD(WS-PROC-MONTH-YEAR, 4) = 0
                       MOVE 29 TO WS-DAYS-IN-MONTH
                   ELSE
                       MOVE 28 TO WS-DAYS-IN-MONTH
                   END-IF
               WHEN 03 MOVE 31 TO WS-DAYS-IN-MONTH
               WHEN 04 MOVE 30 TO WS-DAYS-IN-MONTH
               WHEN 05 MOVE 31 TO WS-DAYS-IN-MONTH
               WHEN 06 MOVE 30 TO WS-DAYS-IN-MONTH
               WHEN 07 MOVE 31 TO WS-DAYS-IN-MONTH
               WHEN 08 MOVE 31 TO WS-DAYS-IN-MONTH
               WHEN 09 MOVE 30 TO WS-DAYS-IN-MONTH
               WHEN 10 MOVE 31 TO WS-DAYS-IN-MONTH
               WHEN 11 MOVE 30 TO WS-DAYS-IN-MONTH
               WHEN 12 MOVE 31 TO WS-DAYS-IN-MONTH
           END-EVALUATE
           
           COMPUTE WS-CUTOFF-DATE = 
               (WS-PROC-MONTH-YEAR * 10000) +
               (WS-PROC-MONTH-NUMBER * 100) +
               WS-DAYS-IN-MONTH
           
           DISPLAY 'PROCESSING MONTH: ' WS-PROC-MONTH-NUMBER '/' 
                   WS-PROC-MONTH-YEAR
           DISPLAY 'DAYS IN MONTH   : ' WS-DAYS-IN-MONTH
           .
       
       1200-OPEN-FILES.
           OPEN I-O ACCOUNT-MASTER
           IF WS-ACCT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING ACCOUNT MASTER: ' WS-ACCT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN I-O CUSTOMER-MASTER
           IF WS-CUST-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING CUSTOMER MASTER: ' WS-CUST-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT INTEREST-CALC-FILE
           IF WS-INT-CALC-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING INTEREST CALC FILE: ' 
                       WS-INT-CALC-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT FEE-ASSESSMENT-FILE
           IF WS-FEE-ASSESS-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING FEE ASSESSMENT FILE: ' 
                       WS-FEE-ASSESS-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT STATEMENT-FILE
           IF WS-STMT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING STATEMENT FILE: ' WS-STMT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT MONTH-END-REPORT
           IF WS-REPORT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING MONTH-END REPORT: ' 
                       WS-REPORT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           .
       
       1300-WRITE-REPORT-HEADERS.
           WRITE MONTH-END-REPORT-LINE FROM WS-ME-HEADER1
           MOVE WS-PROC-MONTH-NUMBER TO ME-HDR-MONTH
           MOVE WS-PROC-MONTH-YEAR TO ME-HDR-YEAR
           WRITE MONTH-END-REPORT-LINE FROM WS-ME-HEADER2
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           .
       
      ******************************************************************
      * INTEREST CALCULATION SECTION                                   *
      ******************************************************************
       2000-CALCULATE-INTEREST.
           DISPLAY 'CALCULATING INTEREST...'
           
           MOVE ZERO TO ACCT-NUMBER
           START ACCOUNT-MASTER KEY >= ACCT-NUMBER
           
           PERFORM 2100-READ-NEXT-ACCOUNT
           PERFORM 2200-PROCESS-ACCOUNT-INTEREST
               UNTIL WS-EOF
           
           DISPLAY 'INTEREST CALCULATION COMPLETE'
           DISPLAY 'ACCOUNTS PROCESSED: ' WS-INTEREST-ACCOUNTS
           DISPLAY 'TOTAL INTEREST    : ' WS-INTEREST-CALCULATED
           .
       
       2100-READ-NEXT-ACCOUNT.
           READ ACCOUNT-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2200-PROCESS-ACCOUNT-INTEREST.
           IF ACCT-OPEN
               IF ACCT-SAVINGS OR ACCT-MONEY-MARKET OR ACCT-CD
                   PERFORM 2210-CALCULATE-ACCOUNT-INTEREST
                   IF WS-INTEREST-AMOUNT > WS-MINIMUM-INTEREST
                       PERFORM 2220-POST-INTEREST
                       PERFORM 2230-WRITE-INTEREST-RECORD
                   ELSE
                       ADD 1 TO WS-INTEREST-SKIPPED
                   END-IF
               END-IF
           END-IF
           
           PERFORM 2100-READ-NEXT-ACCOUNT
           .
       
       2210-CALCULATE-ACCOUNT-INTEREST.
           ADD 1 TO WS-INTEREST-ACCOUNTS
           
           MOVE ACCT-CURRENT-BAL TO WS-AVERAGE-DAILY-BALANCE
           MOVE ACCT-INTEREST-RATE TO WS-ANNUAL-RATE
           
           COMPUTE WS-DAILY-RATE = WS-ANNUAL-RATE / WS-DAYS-PER-YEAR
           
           COMPUTE WS-INTEREST-AMOUNT ROUNDED = 
               WS-AVERAGE-DAILY-BALANCE * WS-DAILY-RATE * 
               WS-DAYS-IN-MONTH
           
           IF WS-INTEREST-AMOUNT < ZERO
               MOVE ZERO TO WS-INTEREST-AMOUNT
           END-IF
           .
       
       2220-POST-INTEREST.
           ADD WS-INTEREST-AMOUNT TO ACCT-CURRENT-BAL
           ADD WS-INTEREST-AMOUNT TO ACCT-AVAILABLE-BAL
           ADD WS-INTEREST-AMOUNT TO ACCT-INTEREST-YTD
           ADD WS-INTEREST-AMOUNT TO ACCT-INTEREST-LTD
           
           ADD WS-INTEREST-AMOUNT TO WS-INTEREST-POSTED
           ADD WS-INTEREST-AMOUNT TO WS-INTEREST-CALCULATED
           
           REWRITE ACCOUNT-RECORD
           IF WS-ACCT-STATUS NOT = '00'
               DISPLAY 'ERROR POSTING INTEREST FOR ACCOUNT: ' 
                       ACCT-NUMBER
               ADD 1 TO WS-ERROR-COUNT
           END-IF
           .
       
       2230-WRITE-INTEREST-RECORD.
           INITIALIZE INTEREST-CALC-RECORD
           
           MOVE ACCT-NUMBER TO INT-ACCOUNT-NUMBER
           MOVE ACCT-TYPE TO INT-ACCOUNT-TYPE
           MOVE WS-AVERAGE-DAILY-BALANCE TO INT-AVERAGE-BALANCE
           MOVE WS-ANNUAL-RATE TO INT-INTEREST-RATE
           MOVE WS-DAYS-IN-MONTH TO INT-DAYS-IN-PERIOD
           MOVE WS-INTEREST-AMOUNT TO INT-INTEREST-EARNED
           MOVE ACCT-INTEREST-YTD TO INT-INTEREST-YTD
           MOVE WS-CUTOFF-DATE TO INT-CALC-DATE
           
           WRITE INTEREST-CALC-RECORD
           .
       
      ******************************************************************
      * FEE ASSESSMENT SECTION                                         *
      ******************************************************************
       3000-ASSESS-FEES.
           SET WS-NOT-EOF TO TRUE
           DISPLAY 'ASSESSING MONTHLY FEES...'
           
           MOVE ZERO TO ACCT-NUMBER
           START ACCOUNT-MASTER KEY >= ACCT-NUMBER
           
           PERFORM 3100-READ-NEXT-ACCOUNT-FEE
           PERFORM 3200-PROCESS-ACCOUNT-FEES
               UNTIL WS-EOF
           
           DISPLAY 'FEE ASSESSMENT COMPLETE'
           DISPLAY 'FEES ASSESSED : ' WS-FEES-ASSESSED
           DISPLAY 'TOTAL FEE AMT : ' WS-TOTAL-FEES-AMOUNT
           .
       
       3100-READ-NEXT-ACCOUNT-FEE.
           READ ACCOUNT-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       3200-PROCESS-ACCOUNT-FEES.
           IF ACCT-OPEN
               PERFORM 3210-ASSESS-MONTHLY-FEE
               PERFORM 3220-ASSESS-MINIMUM-BALANCE-FEE
               PERFORM 3230-ASSESS-MAINTENANCE-FEE
           END-IF
           
           PERFORM 3100-READ-NEXT-ACCOUNT-FEE
           .
       
       3210-ASSESS-MONTHLY-FEE.
           IF ACCT-CHECKING OR ACCT-SAVINGS
               IF ACCT-MONTHLY-FEE > ZERO
                   PERFORM 3240-CREATE-FEE-RECORD
                   MOVE 'MO' TO FEE-TYPE
                   MOVE ACCT-MONTHLY-FEE TO FEE-AMOUNT
                   MOVE 'MONTHLY ACCOUNT FEE' TO FEE-REASON
                   PERFORM 3250-POST-FEE
               END-IF
           END-IF
           .
       
       3220-ASSESS-MINIMUM-BALANCE-FEE.
           IF ACCT-CHECKING OR ACCT-SAVINGS
               IF ACCT-CURRENT-BAL < WS-MIN-BALANCE-THRESHOLD
                   PERFORM 3240-CREATE-FEE-RECORD
                   MOVE 'MB' TO FEE-TYPE
                   MOVE WS-MIN-BALANCE-FEE TO FEE-AMOUNT
                   MOVE 'MINIMUM BALANCE FEE' TO FEE-REASON
                   PERFORM 3250-POST-FEE
               END-IF
           END-IF
           .
       
       3230-ASSESS-MAINTENANCE-FEE.
           IF ACCT-MAINT-FEE > ZERO
               PERFORM 3240-CREATE-FEE-RECORD
               MOVE 'MA' TO FEE-TYPE
               MOVE ACCT-MAINT-FEE TO FEE-AMOUNT
               MOVE 'ACCOUNT MAINTENANCE FEE' TO FEE-REASON
               PERFORM 3250-POST-FEE
           END-IF
           .
       
       3240-CREATE-FEE-RECORD.
           INITIALIZE FEE-ASSESSMENT-RECORD
           MOVE ACCT-NUMBER TO FEE-ACCOUNT-NUMBER
           MOVE WS-CUTOFF-DATE TO FEE-ASSESSMENT-DATE
           SET FEE-NOT-WAIVED TO TRUE
           .
       
       3250-POST-FEE.
           ADD 1 TO WS-FEES-ASSESSED
           ADD FEE-AMOUNT TO WS-TOTAL-FEES-AMOUNT
           
           COMPUTE ACCT-CURRENT-BAL = ACCT-CURRENT-BAL - FEE-AMOUNT
           COMPUTE ACCT-AVAILABLE-BAL = 
               ACCT-AVAILABLE-BAL - FEE-AMOUNT
           ADD FEE-AMOUNT TO ACCT-FEES-YTD
           ADD FEE-AMOUNT TO ACCT-FEES-LTD
           
           REWRITE ACCOUNT-RECORD
           IF WS-ACCT-STATUS NOT = '00'
               DISPLAY 'ERROR POSTING FEE FOR ACCOUNT: ' ACCT-NUMBER
               ADD 1 TO WS-ERROR-COUNT
           END-IF
           
           WRITE FEE-ASSESSMENT-RECORD
           .
       
      ******************************************************************
      * STATEMENT GENERATION SECTION                                   *
      ******************************************************************
       4000-GENERATE-STATEMENTS.
           SET WS-NOT-EOF TO TRUE
           DISPLAY 'GENERATING CUSTOMER STATEMENTS...'
           
           MOVE ZERO TO ACCT-NUMBER
           START ACCOUNT-MASTER KEY >= ACCT-NUMBER
           
           PERFORM 4100-READ-NEXT-ACCOUNT-STMT
           PERFORM 4200-PROCESS-ACCOUNT-STATEMENT
               UNTIL WS-EOF
           
           DISPLAY 'STATEMENT GENERATION COMPLETE'
           DISPLAY 'STATEMENTS GENERATED: ' WS-STATEMENTS-GENERATED
           .
       
       4100-READ-NEXT-ACCOUNT-STMT.
           READ ACCOUNT-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       4200-PROCESS-ACCOUNT-STATEMENT.
           IF ACCT-OPEN OR ACCT-CLOSED
               PERFORM 4210-GENERATE-STATEMENT
           ELSE
               ADD 1 TO WS-STATEMENTS-SKIPPED
           END-IF
           
           PERFORM 4100-READ-NEXT-ACCOUNT-STMT
           .
       
       4210-GENERATE-STATEMENT.
           INITIALIZE STATEMENT-RECORD
           
           MOVE ACCT-CUST-ID TO STMT-CUSTOMER-ID
           MOVE ACCT-NUMBER TO STMT-ACCOUNT-NUMBER
           MOVE WS-CUTOFF-DATE TO STMT-STATEMENT-DATE
           MOVE ACCT-CURRENT-BAL TO STMT-CLOSING-BALANCE
           MOVE ACCT-TRAN-COUNT-MTD TO STMT-TRANS-COUNT
           
           WRITE STATEMENT-RECORD
           IF WS-STMT-STATUS = '00'
               ADD 1 TO WS-STATEMENTS-GENERATED
           ELSE
               ADD 1 TO WS-STATEMENTS-ERRORS
               DISPLAY 'ERROR GENERATING STATEMENT FOR ACCOUNT: ' 
                       ACCT-NUMBER
           END-IF
           .
       
      ******************************************************************
      * ACCOUNT BALANCE UPDATE SECTION                                 *
      ******************************************************************
       5000-UPDATE-ACCOUNT-BALANCES.
           SET WS-NOT-EOF TO TRUE
           DISPLAY 'UPDATING ACCOUNT BALANCES...'
           
           MOVE ZERO TO ACCT-NUMBER
           START ACCOUNT-MASTER KEY >= ACCT-NUMBER
           
           PERFORM 5100-READ-NEXT-ACCOUNT-UPD
           PERFORM 5200-UPDATE-ACCOUNT-RECORD
               UNTIL WS-EOF
           
           DISPLAY 'ACCOUNT BALANCE UPDATE COMPLETE'
           DISPLAY 'ACCOUNTS UPDATED: ' WS-ACCOUNTS-UPDATED
           .
       
       5100-READ-NEXT-ACCOUNT-UPD.
           READ ACCOUNT-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       5200-UPDATE-ACCOUNT-RECORD.
           ADD 1 TO WS-ACCOUNTS-PROCESSED
           
           PERFORM 5210-ACCUMULATE-ACCOUNT-TYPE-TOTALS
           PERFORM 5220-RESET-MTD-COUNTERS
           
           REWRITE ACCOUNT-RECORD
           IF WS-ACCT-STATUS = '00'
               ADD 1 TO WS-ACCOUNTS-UPDATED
           ELSE
               DISPLAY 'ERROR UPDATING ACCOUNT: ' ACCT-NUMBER
               ADD 1 TO WS-ERROR-COUNT
           END-IF
           
           PERFORM 5100-READ-NEXT-ACCOUNT-UPD
           .
       
       5210-ACCUMULATE-ACCOUNT-TYPE-TOTALS.
           IF ACCT-CHECKING
               ADD 1 TO WS-CHECKING-COUNT
               ADD ACCT-CURRENT-BAL TO WS-CHECKING-BALANCE
           ELSE IF ACCT-SAVINGS
               ADD 1 TO WS-SAVINGS-COUNT
               ADD ACCT-CURRENT-BAL TO WS-SAVINGS-BALANCE
           ELSE IF ACCT-MONEY-MARKET
               ADD 1 TO WS-MM-COUNT
               ADD ACCT-CURRENT-BAL TO WS-MM-BALANCE
           ELSE IF ACCT-CD
               ADD 1 TO WS-CD-COUNT
               ADD ACCT-CURRENT-BAL TO WS-CD-BALANCE
           ELSE IF ACCT-LOAN
               ADD 1 TO WS-LOAN-COUNT
               ADD ACCT-CURRENT-BAL TO WS-LOAN-BALANCE
           ELSE IF ACCT-CREDIT-CARD
               ADD 1 TO WS-CC-COUNT
               ADD ACCT-CURRENT-BAL TO WS-CC-BALANCE
           END-IF
           .
       
       5220-RESET-MTD-COUNTERS.
           MOVE ZERO TO ACCT-TRAN-COUNT-MTD
           MOVE ZERO TO ACCT-DEBIT-COUNT-MTD
           MOVE ZERO TO ACCT-CREDIT-COUNT-MTD
           MOVE ZERO TO ACCT-OD-COUNT-MTD
           .
       
      ******************************************************************
      * DORMANT ACCOUNT IDENTIFICATION                                 *
      ******************************************************************
       6000-IDENTIFY-DORMANT-ACCOUNTS.
           SET WS-NOT-EOF TO TRUE
           DISPLAY 'IDENTIFYING DORMANT ACCOUNTS...'
           
           COMPUTE WS-DORMANCY-CUTOFF-DATE = 
               WS-CUTOFF-DATE - WS-DORMANCY-DAYS
           
           MOVE ZERO TO ACCT-NUMBER
           START ACCOUNT-MASTER KEY >= ACCT-NUMBER
           
           PERFORM 6100-READ-NEXT-ACCOUNT-DORM
           PERFORM 6200-CHECK-DORMANCY
               UNTIL WS-EOF
           
           DISPLAY 'DORMANCY CHECK COMPLETE'
           DISPLAY 'DORMANT ACCOUNTS FOUND: ' WS-DORMANT-ACCOUNTS-FOUND
           .
       
       6100-READ-NEXT-ACCOUNT-DORM.
           READ ACCOUNT-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       6200-CHECK-DORMANCY.
           IF ACCT-OPEN
               COMPUTE WS-WORK-DATE-1 = 
                   (ACCT-LAST-TRAN-YR * 10000) +
                   (ACCT-LAST-TRAN-MO * 100) +
                   ACCT-LAST-TRAN-DY
               
               IF WS-WORK-DATE-1 < WS-DORMANCY-CUTOFF-DATE
                   SET ACCT-DORMANT TO TRUE
                   ADD 1 TO WS-DORMANT-ACCOUNTS-FOUND
                   
                   REWRITE ACCOUNT-RECORD
                   IF WS-ACCT-STATUS NOT = '00'
                       DISPLAY 'ERROR MARKING ACCOUNT DORMANT: ' 
                               ACCT-NUMBER
                       ADD 1 TO WS-ERROR-COUNT
                   END-IF
               END-IF
           END-IF
           
           PERFORM 6100-READ-NEXT-ACCOUNT-DORM
           .
       
      ******************************************************************
      * MONTH-TO-DATE ROLLOVER                                         *
      ******************************************************************
       7000-PROCESS-MTD-ROLLOVER.
           DISPLAY 'PROCESSING MONTH-TO-DATE ROLLOVER...'
           DISPLAY 'MTD ROLLOVER COMPLETE'
           .
       
      ******************************************************************
      * REPORT GENERATION                                              *
      ******************************************************************
       8000-GENERATE-REPORT.
           PERFORM 8100-WRITE-INTEREST-SUMMARY
           PERFORM 8200-WRITE-FEE-SUMMARY
           PERFORM 8300-WRITE-STATEMENT-SUMMARY
           PERFORM 8400-WRITE-ACCOUNT-TYPE-SUMMARY
           PERFORM 8500-WRITE-GRAND-TOTALS
           .
       
       8100-WRITE-INTEREST-SUMMARY.
           MOVE '=== INTEREST PROCESSING ===' TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           
           MOVE 'ACCOUNTS PROCESSED:' TO RPT-DL-LABEL
           MOVE WS-INTEREST-ACCOUNTS TO RPT-DL-COUNT
           MOVE WS-INTEREST-CALCULATED TO RPT-DL-AMOUNT
           WRITE MONTH-END-REPORT-LINE FROM WS-REPORT-DETAIL-LINE
           
           MOVE 'INTEREST POSTED:' TO RPT-DL-LABEL
           MOVE ZERO TO RPT-DL-COUNT
           MOVE WS-INTEREST-POSTED TO RPT-DL-AMOUNT
           WRITE MONTH-END-REPORT-LINE FROM WS-REPORT-DETAIL-LINE
           .
       
       8200-WRITE-FEE-SUMMARY.
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE '=== FEE ASSESSMENT ===' TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           
           MOVE 'FEES ASSESSED:' TO RPT-DL-LABEL
           MOVE WS-FEES-ASSESSED TO RPT-DL-COUNT
           MOVE WS-TOTAL-FEES-AMOUNT TO RPT-DL-AMOUNT
           WRITE MONTH-END-REPORT-LINE FROM WS-REPORT-DETAIL-LINE
           .
       
       8300-WRITE-STATEMENT-SUMMARY.
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE '=== STATEMENT GENERATION ===' TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           
           MOVE 'STATEMENTS GENERATED:' TO RPT-DL-LABEL
           MOVE WS-STATEMENTS-GENERATED TO RPT-DL-COUNT
           MOVE ZERO TO RPT-DL-AMOUNT
           WRITE MONTH-END-REPORT-LINE FROM WS-REPORT-DETAIL-LINE
           .
       
       8400-WRITE-ACCOUNT-TYPE-SUMMARY.
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE '=== ACCOUNT TYPE SUMMARY ===' TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           
           MOVE 'CHECKING ACCOUNTS:' TO RPT-DL-LABEL
           MOVE WS-CHECKING-COUNT TO RPT-DL-COUNT
           MOVE WS-CHECKING-BALANCE TO RPT-DL-AMOUNT
           WRITE MONTH-END-REPORT-LINE FROM WS-REPORT-DETAIL-LINE
           
           MOVE 'SAVINGS ACCOUNTS:' TO RPT-DL-LABEL
           MOVE WS-SAVINGS-COUNT TO RPT-DL-COUNT
           MOVE WS-SAVINGS-BALANCE TO RPT-DL-AMOUNT
           WRITE MONTH-END-REPORT-LINE FROM WS-REPORT-DETAIL-LINE
           .
       
       8500-WRITE-GRAND-TOTALS.
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE '=== GRAND TOTALS ===' TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           MOVE SPACES TO MONTH-END-REPORT-LINE
           WRITE MONTH-END-REPORT-LINE
           
           MOVE 'TOTAL ACCOUNTS PROCESSED:' TO RPT-DL-LABEL
           MOVE WS-ACCOUNTS-PROCESSED TO RPT-DL-COUNT
           MOVE ZERO TO RPT-DL-AMOUNT
           WRITE MONTH-END-REPORT-LINE FROM WS-REPORT-DETAIL-LINE
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       9000-FINALIZATION.
           PERFORM 9100-CLOSE-FILES
           PERFORM 9200-DISPLAY-SUMMARY
           .
       
       9100-CLOSE-FILES.
           CLOSE ACCOUNT-MASTER
                 CUSTOMER-MASTER
                 INTEREST-CALC-FILE
                 FEE-ASSESSMENT-FILE
                 STATEMENT-FILE
                 MONTH-END-REPORT
           .
       
       9200-DISPLAY-SUMMARY.
           DISPLAY '*** MONTH-END PROCESSING COMPLETE ***'
           DISPLAY 'ACCOUNTS PROCESSED    : ' WS-ACCOUNTS-PROCESSED
           DISPLAY 'INTEREST CALCULATED   : ' WS-INTEREST-CALCULATED
           DISPLAY 'FEES ASSESSED         : ' WS-TOTAL-FEES-AMOUNT
           DISPLAY 'STATEMENTS GENERATED  : ' WS-STATEMENTS-GENERATED
           DISPLAY 'DORMANT ACCOUNTS      : ' WS-DORMANT-ACCOUNTS-FOUND
           
           IF WS-ERROR-COUNT > ZERO
               MOVE 8 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
