       IDENTIFICATION DIVISION.
       PROGRAM-ID. ACCTPROC.
      ******************************************************************
      * PROGRAM NAME: ACCTPROC                                         *
      * DESCRIPTION:  ACCOUNT PROCESSING SYSTEM                        *
      *               HANDLES ACCOUNT TRANSACTIONS AND BALANCING       *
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
           SELECT ACCOUNT-MASTER-FILE
               ASSIGN TO "ACCTMAS"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS ACCT-NUMBER
               ALTERNATE RECORD KEY IS ACCT-CUST-ID WITH DUPLICATES
               FILE STATUS IS WS-ACCT-FILE-STATUS.
           
           SELECT TRANSACTION-INPUT-FILE
               ASSIGN TO "TRANIN"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-TRAN-INPUT-STATUS.
           
           SELECT TRANSACTION-JOURNAL-FILE
               ASSIGN TO "TRANJOURN"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-JOURNAL-STATUS.
           
           SELECT BALANCE-REPORT-FILE
               ASSIGN TO "BALRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-REPORT-STATUS.
           
           SELECT ERROR-LOG-FILE
               ASSIGN TO "ERRORLOG"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-ERROR-LOG-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  ACCOUNT-MASTER-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       COPY ACCOUNT-REC.
       
       FD  TRANSACTION-INPUT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 150 CHARACTERS.
       01  TRANSACTION-INPUT-RECORD.
           05  TRN-ACCOUNT-NUMBER          PIC 9(12).
           05  TRN-TRANSACTION-TYPE        PIC X(02).
               88  TRN-DEBIT               VALUE 'DB'.
               88  TRN-CREDIT              VALUE 'CR'.
               88  TRN-TRANSFER            VALUE 'TR'.
               88  TRN-FEE                 VALUE 'FE'.
               88  TRN-INTEREST            VALUE 'IN'.
           05  TRN-AMOUNT                  PIC 9(09)V99.
           05  TRN-TRANS-DATE.
               10  TRN-TRANS-YEAR          PIC 9(04).
               10  TRN-TRANS-MONTH         PIC 9(02).
               10  TRN-TRANS-DAY           PIC 9(02).
           05  TRN-TRANS-TIME.
               10  TRN-TRANS-HOUR          PIC 9(02).
               10  TRN-TRANS-MIN           PIC 9(02).
               10  TRN-TRANS-SEC           PIC 9(02).
           05  TRN-DESCRIPTION             PIC X(40).
           05  TRN-REFERENCE-NUM           PIC X(20).
           05  TRN-TARGET-ACCOUNT          PIC 9(12).
           05  TRN-USER-ID                 PIC X(08).
           05  TRN-BRANCH-CODE             PIC X(04).
           05  FILLER                      PIC X(20).
       
       FD  TRANSACTION-JOURNAL-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  JOURNAL-RECORD.
           05  JOUR-SEQUENCE-NUM           PIC 9(12).
           05  JOUR-ACCOUNT-NUMBER         PIC 9(12).
           05  JOUR-TRANS-TYPE             PIC X(02).
           05  JOUR-AMOUNT                 PIC S9(11)V99 COMP-3.
           05  JOUR-DATE-TIME              PIC X(14).
           05  JOUR-DESCRIPTION            PIC X(40).
           05  JOUR-REFERENCE-NUM          PIC X(20).
           05  JOUR-BALANCE-BEFORE         PIC S9(11)V99 COMP-3.
           05  JOUR-BALANCE-AFTER          PIC S9(11)V99 COMP-3.
           05  JOUR-USER-ID                PIC X(08).
           05  JOUR-STATUS                 PIC X(10).
           05  FILLER                      PIC X(40).
       
       FD  BALANCE-REPORT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  BALANCE-REPORT-RECORD           PIC X(132).
       
       FD  ERROR-LOG-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 120 CHARACTERS.
       01  ERROR-LOG-RECORD.
           05  ERR-DATE-TIME               PIC X(14).
           05  ERR-ACCOUNT-NUMBER          PIC 9(12).
           05  ERR-TRANS-TYPE              PIC X(02).
           05  ERR-ERROR-CODE              PIC X(04).
           05  ERR-ERROR-MESSAGE           PIC X(80).
           05  FILLER                      PIC X(08).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-ACCT-FILE-STATUS         PIC X(02) VALUE SPACES.
           05  WS-TRAN-INPUT-STATUS        PIC X(02) VALUE SPACES.
           05  WS-JOURNAL-STATUS           PIC X(02) VALUE SPACES.
           05  WS-REPORT-STATUS            PIC X(02) VALUE SPACES.
           05  WS-ERROR-LOG-STATUS         PIC X(02) VALUE SPACES.
       
       01  WS-ACCOUNT-WORK-AREA.
           05  WS-ACCT-NUM-SAVE            PIC 9(12).
           05  WS-PREV-BALANCE             PIC S9(11)V99 COMP-3.
           05  WS-NEW-BALANCE              PIC S9(11)V99 COMP-3.
           05  WS-AVAILABLE-CALC           PIC S9(11)V99 COMP-3.
       
       01  WS-TRANSACTION-COUNTERS.
           05  WS-TRANS-READ-COUNT         PIC 9(09) COMP VALUE ZERO.
           05  WS-TRANS-POSTED-COUNT       PIC 9(09) COMP VALUE ZERO.
           05  WS-TRANS-REJECTED-COUNT     PIC 9(07) COMP VALUE ZERO.
           05  WS-DEBIT-TRANS-COUNT        PIC 9(09) COMP VALUE ZERO.
           05  WS-CREDIT-TRANS-COUNT       PIC 9(09) COMP VALUE ZERO.
           05  WS-TRANSFER-COUNT           PIC 9(07) COMP VALUE ZERO.
           05  WS-FEE-TRANS-COUNT          PIC 9(07) COMP VALUE ZERO.
           05  WS-INTEREST-TRANS-COUNT     PIC 9(07) COMP VALUE ZERO.
           05  WS-OVERDRAFT-COUNT          PIC 9(05) COMP VALUE ZERO.
       
       01  WS-TRANSACTION-TOTALS.
           05  WS-DEBIT-AMT-TOTAL          PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-CREDIT-AMT-TOTAL         PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-FEE-AMT-TOTAL            PIC S9(11)V99 COMP-3 VALUE ZERO.
           05  WS-INTEREST-AMT-TOTAL       PIC S9(11)V99 COMP-3 VALUE ZERO.
           05  WS-NET-TRANSACTION-AMT      PIC S9(13)V99 COMP-3 VALUE ZERO.
       
       01  WS-JOURNAL-SEQUENCE             PIC 9(12) COMP VALUE ZERO.
       
       01  WS-VALIDATION-RESULTS.
           05  WS-ACCT-VALID               PIC X(01) VALUE 'N'.
               88  WS-ACCT-IS-VALID        VALUE 'Y'.
               88  WS-ACCT-IS-INVALID      VALUE 'N'.
           05  WS-BALANCE-OK               PIC X(01) VALUE 'N'.
               88  WS-SUFFICIENT-FUNDS     VALUE 'Y'.
               88  WS-INSUFFICIENT-FUNDS   VALUE 'N'.
           05  WS-TRANS-VALID              PIC X(01) VALUE 'N'.
               88  WS-TRANS-IS-VALID       VALUE 'Y'.
               88  WS-TRANS-IS-INVALID     VALUE 'N'.
           05  WS-LIMIT-CHECK              PIC X(01) VALUE 'Y'.
               88  WS-WITHIN-LIMIT         VALUE 'Y'.
               88  WS-EXCEEDS-LIMIT        VALUE 'N'.
       
       01  WS-REPORT-HEADERS.
           05  WS-REPORT-HEADER1.
               10  FILLER                  PIC X(50) VALUE
                   '*** ACCOUNT PROCESSING BALANCE REPORT ***'.
               10  FILLER                  PIC X(82) VALUE SPACES.
           05  WS-REPORT-HEADER2.
               10  FILLER                  PIC X(12) VALUE 
                   'ACCOUNT NUM'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(14) VALUE 
                   'ACCOUNT TYPE'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(15) VALUE 
                   'CURRENT BALANCE'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(17) VALUE 
                   'AVAILABLE BALANCE'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(06) VALUE 'STATUS'.
               10  FILLER                  PIC X(60) VALUE SPACES.
       
       01  WS-REPORT-DETAIL-LINE.
           05  RPT-ACCOUNT-NUM             PIC Z(11)9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  RPT-ACCOUNT-TYPE            PIC X(14).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  RPT-CURRENT-BAL             PIC $$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  RPT-AVAILABLE-BAL           PIC $$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  RPT-STATUS                  PIC X(06).
           05  FILLER                      PIC X(44) VALUE SPACES.
       
       01  WS-REPORT-SUMMARY-LINE.
           05  SUMM-LABEL                  PIC X(30).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  SUMM-AMOUNT                 PIC $$$,$$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  SUMM-COUNT                  PIC ZZZ,ZZZ,ZZ9.
           05  FILLER                      PIC X(60) VALUE SPACES.
       
       01  WS-OVERDRAFT-WORK-FIELDS.
           05  WS-OD-CALC-AMOUNT           PIC S9(09)V99 COMP-3.
           05  WS-OD-FEE-AMOUNT            PIC 9(05)V99 COMP-3.
           05  WS-OD-FEE-STANDARD          PIC 9(05)V99 COMP-3 VALUE 35.00.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'ACCTPROC'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
           05  WS-MIN-BALANCE              PIC S9(09)V99 COMP-3 
               VALUE -10000.00.
           05  WS-MAX-TRANSACTION          PIC 9(09)V99 COMP-3 
               VALUE 999999.99.
       
       01  WS-DATE-TIME-WORK.
           05  WS-DATETIME-STAMP.
               10  WS-DT-YEAR              PIC 9(04).
               10  WS-DT-MONTH             PIC 9(02).
               10  WS-DT-DAY               PIC 9(02).
               10  WS-DT-HOUR              PIC 9(02).
               10  WS-DT-MINUTE            PIC 9(02).
               10  WS-DT-SECOND            PIC 9(02).
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-PROCESS-TRANSACTIONS
               UNTIL WS-EOF
           PERFORM 3000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-TRANSACTION-COUNTERS
                      WS-TRANSACTION-TOTALS
           
           MOVE 'ACCTPROC' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           MOVE WS-CURR-YEAR TO WS-RUN-YEAR
           MOVE WS-CURR-MONTH TO WS-RUN-MONTH
           MOVE WS-CURR-DAY TO WS-RUN-DAY
           
           PERFORM 1100-OPEN-FILES
           PERFORM 1200-WRITE-REPORT-HEADERS
           .
       
       1100-OPEN-FILES.
           OPEN INPUT TRANSACTION-INPUT-FILE
           IF WS-TRAN-INPUT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING TRANSACTION INPUT FILE: '
                       WS-TRAN-INPUT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN I-O ACCOUNT-MASTER-FILE
           IF WS-ACCT-FILE-STATUS NOT = '00' AND
              WS-ACCT-FILE-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING ACCOUNT MASTER FILE: '
                       WS-ACCT-FILE-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           IF WS-ACCT-FILE-STATUS = '35'
               CLOSE ACCOUNT-MASTER-FILE
               OPEN OUTPUT ACCOUNT-MASTER-FILE
               CLOSE ACCOUNT-MASTER-FILE
               OPEN I-O ACCOUNT-MASTER-FILE
           END-IF
           
           OPEN OUTPUT TRANSACTION-JOURNAL-FILE
           IF WS-JOURNAL-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING JOURNAL FILE: '
                       WS-JOURNAL-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT BALANCE-REPORT-FILE
           IF WS-REPORT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING REPORT FILE: '
                       WS-REPORT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN EXTEND ERROR-LOG-FILE
           IF WS-ERROR-LOG-STATUS NOT = '00' AND
              WS-ERROR-LOG-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING ERROR LOG FILE: '
                       WS-ERROR-LOG-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           IF WS-ERROR-LOG-STATUS = '35'
               CLOSE ERROR-LOG-FILE
               OPEN OUTPUT ERROR-LOG-FILE
               CLOSE ERROR-LOG-FILE
               OPEN EXTEND ERROR-LOG-FILE
           END-IF
           .
       
       1200-WRITE-REPORT-HEADERS.
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-HEADER1
           MOVE SPACES TO BALANCE-REPORT-RECORD
           WRITE BALANCE-REPORT-RECORD
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-HEADER2
           MOVE ALL '-' TO BALANCE-REPORT-RECORD
           WRITE BALANCE-REPORT-RECORD
           .
       
      ******************************************************************
      * TRANSACTION PROCESSING SECTION                                 *
      ******************************************************************
       2000-PROCESS-TRANSACTIONS.
           PERFORM 2100-READ-TRANSACTION
           IF NOT WS-EOF
               PERFORM 2200-VALIDATE-TRANSACTION
               IF WS-TRANS-IS-VALID
                   PERFORM 2300-POST-TRANSACTION
               ELSE
                   ADD 1 TO WS-TRANS-REJECTED-COUNT
                   PERFORM 2900-WRITE-ERROR-LOG
               END-IF
           END-IF
           .
       
       2100-READ-TRANSACTION.
           READ TRANSACTION-INPUT-FILE
               AT END
                   SET WS-EOF TO TRUE
               NOT AT END
                   ADD 1 TO WS-TRANS-READ-COUNT
           END-READ
           .
       
       2200-VALIDATE-TRANSACTION.
           SET WS-TRANS-IS-VALID TO TRUE
           
           IF TRN-ACCOUNT-NUMBER = ZERO OR
              TRN-ACCOUNT-NUMBER > 999999999999
               SET WS-TRANS-IS-INVALID TO TRUE
               MOVE '0001' TO WS-ERROR-CODE
               MOVE 'INVALID ACCOUNT NUMBER' TO WS-ERROR-TEXT
           END-IF
           
           IF TRN-AMOUNT = ZERO OR TRN-AMOUNT > WS-MAX-TRANSACTION
               SET WS-TRANS-IS-INVALID TO TRUE
               MOVE '0002' TO WS-ERROR-CODE
               MOVE 'INVALID TRANSACTION AMOUNT' TO WS-ERROR-TEXT
           END-IF
           
           IF NOT TRN-DEBIT AND NOT TRN-CREDIT AND
              NOT TRN-TRANSFER AND NOT TRN-FEE AND
              NOT TRN-INTEREST
               SET WS-TRANS-IS-INVALID TO TRUE
               MOVE '0003' TO WS-ERROR-CODE
               MOVE 'INVALID TRANSACTION TYPE' TO WS-ERROR-TEXT
           END-IF
           
           IF WS-TRANS-IS-VALID
               PERFORM 2210-VALIDATE-ACCOUNT-EXISTS
           END-IF
           
           IF WS-TRANS-IS-VALID
               PERFORM 2220-VALIDATE-ACCOUNT-STATUS
           END-IF
           
           IF WS-TRANS-IS-VALID AND (TRN-DEBIT OR TRN-FEE)
               PERFORM 2230-VALIDATE-SUFFICIENT-FUNDS
           END-IF
           .
       
       2210-VALIDATE-ACCOUNT-EXISTS.
           MOVE TRN-ACCOUNT-NUMBER TO ACCT-NUMBER
           READ ACCOUNT-MASTER-FILE
               INVALID KEY
                   SET WS-TRANS-IS-INVALID TO TRUE
                   MOVE '0004' TO WS-ERROR-CODE
                   MOVE 'ACCOUNT NOT FOUND' TO WS-ERROR-TEXT
           END-READ
           .
       
       2220-VALIDATE-ACCOUNT-STATUS.
           IF NOT ACCT-OPEN
               SET WS-TRANS-IS-INVALID TO TRUE
               MOVE '0005' TO WS-ERROR-CODE
               MOVE 'ACCOUNT IS NOT OPEN' TO WS-ERROR-TEXT
           END-IF
           .
       
       2230-VALIDATE-SUFFICIENT-FUNDS.
           COMPUTE WS-AVAILABLE-CALC = 
               ACCT-AVAILABLE-BAL - TRN-AMOUNT
           
           IF WS-AVAILABLE-CALC < ZERO
               IF NOT OD-PROTECTION-YES
                   SET WS-TRANS-IS-INVALID TO TRUE
                   MOVE '0006' TO WS-ERROR-CODE
                   MOVE 'INSUFFICIENT FUNDS' TO WS-ERROR-TEXT
               ELSE
                   IF WS-AVAILABLE-CALC < (ACCT-OD-LIMIT * -1)
                       SET WS-TRANS-IS-INVALID TO TRUE
                       MOVE '0007' TO WS-ERROR-CODE
                       MOVE 'EXCEEDS OVERDRAFT LIMIT' TO WS-ERROR-TEXT
                   ELSE
                       SET WS-INSUFFICIENT-FUNDS TO TRUE
                   END-IF
               END-IF
           END-IF
           .
       
       2300-POST-TRANSACTION.
           MOVE ACCT-CURRENT-BAL TO WS-PREV-BALANCE
           
           EVALUATE TRUE
               WHEN TRN-DEBIT
                   PERFORM 2310-POST-DEBIT
               WHEN TRN-CREDIT
                   PERFORM 2320-POST-CREDIT
               WHEN TRN-TRANSFER
                   PERFORM 2330-POST-TRANSFER
               WHEN TRN-FEE
                   PERFORM 2340-POST-FEE
               WHEN TRN-INTEREST
                   PERFORM 2350-POST-INTEREST
           END-EVALUATE
           
           PERFORM 2400-UPDATE-ACCOUNT-RECORD
           PERFORM 2500-WRITE-JOURNAL-ENTRY
           .
       
       2310-POST-DEBIT.
           COMPUTE ACCT-CURRENT-BAL = ACCT-CURRENT-BAL - TRN-AMOUNT
           COMPUTE ACCT-AVAILABLE-BAL = 
               ACCT-AVAILABLE-BAL - TRN-AMOUNT
           
           ADD 1 TO ACCT-DEBIT-COUNT-MTD
           ADD 1 TO WS-DEBIT-TRANS-COUNT
           ADD TRN-AMOUNT TO WS-DEBIT-AMT-TOTAL
           
           IF ACCT-CURRENT-BAL < ZERO
               PERFORM 2315-APPLY-OVERDRAFT-FEE
           END-IF
           .
       
       2315-APPLY-OVERDRAFT-FEE.
           ADD WS-OD-FEE-STANDARD TO ACCT-FEES-YTD
           COMPUTE ACCT-CURRENT-BAL = 
               ACCT-CURRENT-BAL - WS-OD-FEE-STANDARD
           COMPUTE ACCT-AVAILABLE-BAL = 
               ACCT-AVAILABLE-BAL - WS-OD-FEE-STANDARD
           ADD 1 TO ACCT-OD-COUNT-MTD
           ADD 1 TO ACCT-OD-COUNT-YTD
           ADD 1 TO WS-OVERDRAFT-COUNT
           .
       
       2320-POST-CREDIT.
           COMPUTE ACCT-CURRENT-BAL = ACCT-CURRENT-BAL + TRN-AMOUNT
           COMPUTE ACCT-AVAILABLE-BAL = 
               ACCT-AVAILABLE-BAL + TRN-AMOUNT
           
           ADD 1 TO ACCT-CREDIT-COUNT-MTD
           ADD 1 TO WS-CREDIT-TRANS-COUNT
           ADD TRN-AMOUNT TO WS-CREDIT-AMT-TOTAL
           .
       
       2330-POST-TRANSFER.
           COMPUTE ACCT-CURRENT-BAL = ACCT-CURRENT-BAL - TRN-AMOUNT
           COMPUTE ACCT-AVAILABLE-BAL = 
               ACCT-AVAILABLE-BAL - TRN-AMOUNT
           
           ADD 1 TO WS-TRANSFER-COUNT
           
           IF TRN-TARGET-ACCOUNT NOT = ZERO
               PERFORM 2335-POST-TRANSFER-TARGET
           END-IF
           .
       
       2335-POST-TRANSFER-TARGET.
           MOVE TRN-TARGET-ACCOUNT TO ACCT-NUMBER
           READ ACCOUNT-MASTER-FILE
               INVALID KEY
                   MOVE '0008' TO WS-ERROR-CODE
                   MOVE 'TARGET ACCOUNT NOT FOUND' TO WS-ERROR-TEXT
                   PERFORM 2900-WRITE-ERROR-LOG
               NOT INVALID KEY
                   COMPUTE ACCT-CURRENT-BAL = 
                       ACCT-CURRENT-BAL + TRN-AMOUNT
                   COMPUTE ACCT-AVAILABLE-BAL = 
                       ACCT-AVAILABLE-BAL + TRN-AMOUNT
                   PERFORM 2400-UPDATE-ACCOUNT-RECORD
           END-READ
           
           MOVE TRN-ACCOUNT-NUMBER TO ACCT-NUMBER
           READ ACCOUNT-MASTER-FILE
           END-READ
           .
       
       2340-POST-FEE.
           COMPUTE ACCT-CURRENT-BAL = ACCT-CURRENT-BAL - TRN-AMOUNT
           COMPUTE ACCT-AVAILABLE-BAL = 
               ACCT-AVAILABLE-BAL - TRN-AMOUNT
           
           ADD TRN-AMOUNT TO ACCT-FEES-YTD
           ADD TRN-AMOUNT TO ACCT-FEES-LTD
           ADD 1 TO WS-FEE-TRANS-COUNT
           ADD TRN-AMOUNT TO WS-FEE-AMT-TOTAL
           .
       
       2350-POST-INTEREST.
           COMPUTE ACCT-CURRENT-BAL = ACCT-CURRENT-BAL + TRN-AMOUNT
           COMPUTE ACCT-AVAILABLE-BAL = 
               ACCT-AVAILABLE-BAL + TRN-AMOUNT
           
           ADD TRN-AMOUNT TO ACCT-INTEREST-YTD
           ADD TRN-AMOUNT TO ACCT-INTEREST-LTD
           ADD 1 TO WS-INTEREST-TRANS-COUNT
           ADD TRN-AMOUNT TO WS-INTEREST-AMT-TOTAL
           .
       
       2400-UPDATE-ACCOUNT-RECORD.
           MOVE WS-CURR-YEAR TO ACCT-LAST-TRAN-YR
           MOVE WS-CURR-MONTH TO ACCT-LAST-TRAN-MO
           MOVE WS-CURR-DAY TO ACCT-LAST-TRAN-DY
           MOVE TRN-TRANSACTION-TYPE TO ACCT-LAST-TRAN-TYPE
           MOVE TRN-AMOUNT TO ACCT-LAST-TRAN-AMT
           ADD 1 TO ACCT-TRAN-COUNT-MTD
           ADD 1 TO ACCT-TRAN-COUNT-YTD
           
           MOVE WS-CURR-YEAR TO ACCT-UPDATE-YEAR
           MOVE WS-CURR-MONTH TO ACCT-UPDATE-MONTH
           MOVE WS-CURR-DAY TO ACCT-UPDATE-DAY
           MOVE WS-CURR-HOUR TO ACCT-UPDATE-HOUR
           MOVE WS-CURR-MINUTE TO ACCT-UPDATE-MIN
           MOVE WS-CURR-SECOND TO ACCT-UPDATE-SEC
           MOVE TRN-USER-ID TO ACCT-UPDATE-USER
           ADD 1 TO ACCT-UPDATE-COUNT
           
           REWRITE ACCOUNT-RECORD
               INVALID KEY
                   MOVE '0009' TO WS-ERROR-CODE
                   MOVE 'ERROR UPDATING ACCOUNT' TO WS-ERROR-TEXT
                   PERFORM 2900-WRITE-ERROR-LOG
               NOT INVALID KEY
                   ADD 1 TO WS-TRANS-POSTED-COUNT
           END-REWRITE
           .
       
       2500-WRITE-JOURNAL-ENTRY.
           ADD 1 TO WS-JOURNAL-SEQUENCE
           MOVE WS-JOURNAL-SEQUENCE TO JOUR-SEQUENCE-NUM
           MOVE TRN-ACCOUNT-NUMBER TO JOUR-ACCOUNT-NUMBER
           MOVE TRN-TRANSACTION-TYPE TO JOUR-TRANS-TYPE
           MOVE TRN-AMOUNT TO JOUR-AMOUNT
           
           MOVE WS-CURR-YEAR TO WS-DT-YEAR
           MOVE WS-CURR-MONTH TO WS-DT-MONTH
           MOVE WS-CURR-DAY TO WS-DT-DAY
           MOVE WS-CURR-HOUR TO WS-DT-HOUR
           MOVE WS-CURR-MINUTE TO WS-DT-MINUTE
           MOVE WS-CURR-SECOND TO WS-DT-SECOND
           MOVE WS-DATETIME-STAMP TO JOUR-DATE-TIME
           
           MOVE TRN-DESCRIPTION TO JOUR-DESCRIPTION
           MOVE TRN-REFERENCE-NUM TO JOUR-REFERENCE-NUM
           MOVE WS-PREV-BALANCE TO JOUR-BALANCE-BEFORE
           MOVE ACCT-CURRENT-BAL TO JOUR-BALANCE-AFTER
           MOVE TRN-USER-ID TO JOUR-USER-ID
           MOVE 'POSTED' TO JOUR-STATUS
           
           WRITE JOURNAL-RECORD
           .
       
       2900-WRITE-ERROR-LOG.
           MOVE WS-DATETIME-STAMP TO ERR-DATE-TIME
           MOVE TRN-ACCOUNT-NUMBER TO ERR-ACCOUNT-NUMBER
           MOVE TRN-TRANSACTION-TYPE TO ERR-TRANS-TYPE
           MOVE WS-ERROR-CODE TO ERR-ERROR-CODE
           MOVE WS-ERROR-TEXT TO ERR-ERROR-MESSAGE
           WRITE ERROR-LOG-RECORD
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       3000-FINALIZATION.
           PERFORM 3100-WRITE-BALANCE-REPORT
           PERFORM 3200-WRITE-SUMMARY
           PERFORM 3300-CLOSE-FILES
           PERFORM 3400-DISPLAY-TOTALS
           .
       
       3100-WRITE-BALANCE-REPORT.
           MOVE ZERO TO ACCT-NUMBER
           START ACCOUNT-MASTER-FILE KEY >= ACCT-NUMBER
               INVALID KEY
                   DISPLAY 'NO ACCOUNTS TO REPORT'
           END-START
           
           PERFORM 3110-READ-NEXT-ACCOUNT
           PERFORM UNTIL WS-EOF
               PERFORM 3120-WRITE-ACCOUNT-LINE
               PERFORM 3110-READ-NEXT-ACCOUNT
           END-PERFORM
           .
       
       3110-READ-NEXT-ACCOUNT.
           READ ACCOUNT-MASTER-FILE NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       3120-WRITE-ACCOUNT-LINE.
           MOVE ACCT-NUMBER TO RPT-ACCOUNT-NUM
           
           EVALUATE TRUE
               WHEN ACCT-CHECKING
                   MOVE 'CHECKING' TO RPT-ACCOUNT-TYPE
               WHEN ACCT-SAVINGS
                   MOVE 'SAVINGS' TO RPT-ACCOUNT-TYPE
               WHEN ACCT-MONEY-MARKET
                   MOVE 'MONEY MARKET' TO RPT-ACCOUNT-TYPE
               WHEN ACCT-CD
                   MOVE 'CERTIFICATE' TO RPT-ACCOUNT-TYPE
               WHEN ACCT-LOAN
                   MOVE 'LOAN' TO RPT-ACCOUNT-TYPE
               WHEN ACCT-CREDIT-CARD
                   MOVE 'CREDIT CARD' TO RPT-ACCOUNT-TYPE
               WHEN OTHER
                   MOVE 'UNKNOWN' TO RPT-ACCOUNT-TYPE
           END-EVALUATE
           
           MOVE ACCT-CURRENT-BAL TO RPT-CURRENT-BAL
           MOVE ACCT-AVAILABLE-BAL TO RPT-AVAILABLE-BAL
           
           IF ACCT-OPEN
               MOVE 'OPEN' TO RPT-STATUS
           ELSE IF ACCT-CLOSED
               MOVE 'CLOSED' TO RPT-STATUS
           ELSE IF ACCT-FROZEN
               MOVE 'FROZEN' TO RPT-STATUS
           ELSE IF ACCT-DORMANT
               MOVE 'DORMANT' TO RPT-STATUS
           ELSE
               MOVE 'UNKNWN' TO RPT-STATUS
           END-IF
           
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-DETAIL-LINE
           .
       
       3200-WRITE-SUMMARY.
           MOVE SPACES TO BALANCE-REPORT-RECORD
           WRITE BALANCE-REPORT-RECORD
           MOVE ALL '=' TO BALANCE-REPORT-RECORD
           WRITE BALANCE-REPORT-RECORD
           MOVE '*** PROCESSING SUMMARY ***' TO BALANCE-REPORT-RECORD
           WRITE BALANCE-REPORT-RECORD
           MOVE SPACES TO BALANCE-REPORT-RECORD
           WRITE BALANCE-REPORT-RECORD
           
           MOVE 'TRANSACTIONS READ:' TO SUMM-LABEL
           MOVE ZERO TO SUMM-AMOUNT
           MOVE WS-TRANS-READ-COUNT TO SUMM-COUNT
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-SUMMARY-LINE
           
           MOVE 'TRANSACTIONS POSTED:' TO SUMM-LABEL
           MOVE ZERO TO SUMM-AMOUNT
           MOVE WS-TRANS-POSTED-COUNT TO SUMM-COUNT
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-SUMMARY-LINE
           
           MOVE 'TRANSACTIONS REJECTED:' TO SUMM-LABEL
           MOVE ZERO TO SUMM-AMOUNT
           MOVE WS-TRANS-REJECTED-COUNT TO SUMM-COUNT
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-SUMMARY-LINE
           
           MOVE 'TOTAL DEBITS:' TO SUMM-LABEL
           MOVE WS-DEBIT-AMT-TOTAL TO SUMM-AMOUNT
           MOVE WS-DEBIT-TRANS-COUNT TO SUMM-COUNT
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-SUMMARY-LINE
           
           MOVE 'TOTAL CREDITS:' TO SUMM-LABEL
           MOVE WS-CREDIT-AMT-TOTAL TO SUMM-AMOUNT
           MOVE WS-CREDIT-TRANS-COUNT TO SUMM-COUNT
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-SUMMARY-LINE
           
           MOVE 'TOTAL FEES:' TO SUMM-LABEL
           MOVE WS-FEE-AMT-TOTAL TO SUMM-AMOUNT
           MOVE WS-FEE-TRANS-COUNT TO SUMM-COUNT
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-SUMMARY-LINE
           
           MOVE 'TOTAL INTEREST:' TO SUMM-LABEL
           MOVE WS-INTEREST-AMT-TOTAL TO SUMM-AMOUNT
           MOVE WS-INTEREST-TRANS-COUNT TO SUMM-COUNT
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-SUMMARY-LINE
           
           MOVE 'OVERDRAFTS:' TO SUMM-LABEL
           MOVE ZERO TO SUMM-AMOUNT
           MOVE WS-OVERDRAFT-COUNT TO SUMM-COUNT
           WRITE BALANCE-REPORT-RECORD FROM WS-REPORT-SUMMARY-LINE
           .
       
       3300-CLOSE-FILES.
           SET WS-NOT-EOF TO TRUE
           CLOSE ACCOUNT-MASTER-FILE
                 TRANSACTION-INPUT-FILE
                 TRANSACTION-JOURNAL-FILE
                 BALANCE-REPORT-FILE
                 ERROR-LOG-FILE
           .
       
       3400-DISPLAY-TOTALS.
           DISPLAY '*** ACCOUNT PROCESSING COMPLETE ***'
           DISPLAY 'TRANSACTIONS PROCESSED: ' WS-TRANS-READ-COUNT
           DISPLAY 'TRANSACTIONS POSTED   : ' WS-TRANS-POSTED-COUNT
           DISPLAY 'TRANSACTIONS REJECTED : ' WS-TRANS-REJECTED-COUNT
           DISPLAY 'TOTAL DEBITS          : ' WS-DEBIT-AMT-TOTAL
           DISPLAY 'TOTAL CREDITS         : ' WS-CREDIT-AMT-TOTAL
           
           IF WS-TRANS-REJECTED-COUNT > ZERO
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
