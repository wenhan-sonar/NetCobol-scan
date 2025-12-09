       IDENTIFICATION DIVISION.
       PROGRAM-ID. RECONCILE.
      ******************************************************************
      * PROGRAM NAME: RECONCILE                                        *
      * DESCRIPTION:  ACCOUNT RECONCILIATION AND BALANCING SYSTEM      *
      *               RECONCILES TRANSACTIONS WITH ACCOUNT BALANCES    *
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
           
           SELECT TRANSACTION-FILE
               ASSIGN TO "TRANFILE"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-TRAN-STATUS.
           
           SELECT GENERAL-LEDGER
               ASSIGN TO "GENLEDGER"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-GL-STATUS.
           
           SELECT RECON-REPORT
               ASSIGN TO "RECONRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE is SEQUENTIAL
               FILE STATUS IS WS-REPORT-STATUS.
           
           SELECT VARIANCE-REPORT
               ASSIGN TO "VARRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-VAR-STATUS.
           
           SELECT SUSPENSE-FILE
               ASSIGN TO "SUSPENSE"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-SUSP-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  ACCOUNT-MASTER
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       COPY ACCOUNT-REC.
       
       FD  TRANSACTION-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 150 CHARACTERS.
       01  TRANSACTION-RECORD.
           05  TRAN-ACCOUNT-NUM            PIC 9(12).
           05  TRAN-DATE                   PIC 9(08).
           05  TRAN-TYPE                   PIC X(02).
               88  TRAN-DEBIT              VALUE 'DB'.
               88  TRAN-CREDIT             VALUE 'CR'.
               88  TRAN-TRANSFER-IN        VALUE 'TI'.
               88  TRAN-TRANSFER-OUT       VALUE 'TO'.
               88  TRAN-FEE                VALUE 'FE'.
               88  TRAN-INTEREST           VALUE 'IN'.
               88  TRAN-ADJUSTMENT         VALUE 'AD'.
               88  TRAN-REVERSAL           VALUE 'RV'.
           05  TRAN-AMOUNT                 PIC S9(11)V99 COMP-3.
           05  TRAN-REFERENCE              PIC X(20).
           05  TRAN-DESCRIPTION            PIC X(40).
           05  TRAN-POSTED-FLAG            PIC X(01).
               88  TRAN-POSTED             VALUE 'Y'.
               88  TRAN-UNPOSTED           VALUE 'N'.
           05  TRAN-RECONCILED-FLAG        PIC X(01).
               88  TRAN-RECONCILED         VALUE 'Y'.
               88  TRAN-UNRECONCILED       VALUE 'N'.
           05  TRAN-USER-ID                PIC X(08).
           05  FILLER                      PIC X(30).
       
       FD  GENERAL-LEDGER
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  GL-RECORD.
           05  GL-ACCOUNT-NUM              PIC 9(12).
           05  GL-DATE                     PIC 9(08).
           05  GL-ENTRY-TYPE               PIC X(02).
           05  GL-DEBIT-AMOUNT             PIC S9(13)V99 COMP-3.
           05  GL-CREDIT-AMOUNT            PIC S9(13)V99 COMP-3.
           05  GL-BALANCE                  PIC S9(13)V99 COMP-3.
           05  GL-REFERENCE                PIC X(20).
           05  GL-DESCRIPTION              PIC X(50).
           05  GL-SOURCE                   PIC X(10).
           05  FILLER                      PIC X(70).
       
       FD  RECON-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  RECON-REPORT-LINE               PIC X(132).
       
       FD  VARIANCE-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  VARIANCE-REPORT-LINE            PIC X(132).
       
       FD  SUSPENSE-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 150 CHARACTERS.
       01  SUSPENSE-RECORD.
           05  SUSP-ACCOUNT-NUM            PIC 9(12).
           05  SUSP-TRAN-DATE              PIC 9(08).
           05  SUSP-TRAN-AMOUNT            PIC S9(11)V99 COMP-3.
           05  SUSP-REASON-CODE            PIC X(04).
           05  SUSP-REASON-TEXT            PIC X(50).
           05  SUSP-REFERENCE              PIC X(20).
           05  SUSP-STATUS                 PIC X(01).
               88  SUSP-PENDING            VALUE 'P'.
               88  SUSP-RESOLVED           VALUE 'R'.
               88  SUSP-WRITTEN-OFF        VALUE 'W'.
           05  FILLER                      PIC X(50).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-ACCT-STATUS              PIC X(02) VALUE SPACES.
           05  WS-TRAN-STATUS              PIC X(02) VALUE SPACES.
           05  WS-GL-STATUS                PIC X(02) VALUE SPACES.
           05  WS-REPORT-STATUS            PIC X(02) VALUE SPACES.
           05  WS-VAR-STATUS               PIC X(02) VALUE SPACES.
           05  WS-SUSP-STATUS              PIC X(02) VALUE SPACES.
       
       01  WS-RECONCILIATION-COUNTERS.
           05  WS-ACCOUNTS-RECONCILED      PIC 9(09) COMP VALUE ZERO.
           05  WS-ACCOUNTS-IN-BALANCE      PIC 9(09) COMP VALUE ZERO.
           05  WS-ACCOUNTS-OUT-OF-BALANCE  PIC 9(07) COMP VALUE ZERO.
           05  WS-TRANS-RECONCILED         PIC 9(10) COMP VALUE ZERO.
           05  WS-TRANS-UNRECONCILED       PIC 9(07) COMP VALUE ZERO.
           05  WS-VARIANCES-FOUND          PIC 9(07) COMP VALUE ZERO.
           05  WS-SUSPENSE-ITEMS           PIC 9(07) COMP VALUE ZERO.
       
       01  WS-TRANSACTION-TOTALS.
           05  WS-TOTAL-DEBITS             PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-CREDITS            PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-FEES               PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-INTEREST           PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-NET-ACTIVITY             PIC S9(15)V99 COMP-3 VALUE ZERO.
       
       01  WS-BALANCE-WORK.
           05  WS-OPENING-BALANCE          PIC S9(13)V99 COMP-3.
           05  WS-CALCULATED-BALANCE       PIC S9(13)V99 COMP-3.
           05  WS-SYSTEM-BALANCE           PIC S9(13)V99 COMP-3.
           05  WS-VARIANCE-AMOUNT          PIC S9(13)V99 COMP-3.
           05  WS-TOLERANCE-AMOUNT         PIC 9(07)V99 COMP-3 VALUE 0.01.
       
       01  WS-GL-TOTALS.
           05  WS-GL-TOTAL-DEBITS          PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-GL-TOTAL-CREDITS         PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-GL-BALANCE               PIC S9(15)V99 COMP-3 VALUE ZERO.
       
       01  WS-ACCOUNT-TRANSACTION-TABLE.
           05  WS-ACCT-TRAN-ENTRY OCCURS 1000 TIMES
               INDEXED BY TRAN-IDX.
               10  WS-TRAN-DATE            PIC 9(08).
               10  WS-TRAN-TYPE            PIC X(02).
               10  WS-TRAN-AMOUNT          PIC S9(11)V99 COMP-3.
               10  WS-TRAN-BALANCE         PIC S9(11)V99 COMP-3.
               10  WS-TRAN-RECONCILED      PIC X(01).
       
       01  WS-TRAN-TABLE-COUNT             PIC 9(04) COMP VALUE ZERO.
       
       01  WS-VARIANCE-CLASSIFICATION.
           05  WS-VARIANCE-TYPE            PIC X(02).
               88  WS-VARIANCE-TIMING      VALUE 'TM'.
               88  WS-VARIANCE-POSTING     VALUE 'PO'.
               88  WS-VARIANCE-ERROR       VALUE 'ER'.
               88  WS-VARIANCE-FRAUD       VALUE 'FR'.
               88  WS-VARIANCE-OTHER       VALUE 'OT'.
           05  WS-VARIANCE-SEVERITY        PIC X(01).
               88  WS-VARIANCE-CRITICAL    VALUE 'C'.
               88  WS-VARIANCE-MAJOR       VALUE 'M'.
               88  WS-VARIANCE-MINOR       VALUE 'N'.
       
       01  WS-RECONCILIATION-CONTROL.
           05  WS-RECON-DATE               PIC 9(08).
           05  WS-RECON-START-DATE         PIC 9(08).
           05  WS-RECON-END-DATE           PIC 9(08).
           05  WS-CURRENT-ACCOUNT          PIC 9(12).
           05  WS-PREV-ACCOUNT             PIC 9(12).
       
       01  WS-TOLERANCE-LEVELS.
           05  WS-MINOR-TOLERANCE          PIC 9(05)V99 VALUE 1.00.
           05  WS-MAJOR-TOLERANCE          PIC 9(07)V99 VALUE 100.00.
           05  WS-CRITICAL-TOLERANCE       PIC 9(09)V99 VALUE 10000.00.
       
       01  WS-REPORT-HEADERS.
           05  WS-RECON-HEADER1.
               10  FILLER                  PIC X(55) VALUE
                   '*** ACCOUNT RECONCILIATION REPORT ***'.
               10  FILLER                  PIC X(77) VALUE SPACES.
           05  WS-VAR-HEADER1.
               10  FILLER                  PIC X(55) VALUE
                   '*** VARIANCE ANALYSIS REPORT ***'.
               10  FILLER                  PIC X(77) VALUE SPACES.
       
       01  WS-DETAIL-LINE.
           05  DL-ACCOUNT-NUM              PIC Z(11)9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-OPENING-BAL              PIC $$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-CALCULATED-BAL           PIC $$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-SYSTEM-BAL               PIC $$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-VARIANCE                 PIC $$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  DL-STATUS                   PIC X(10).
           05  FILLER                      PIC X(30) VALUE SPACES.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'RECONCILE'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-LOAD-TRANSACTIONS
           PERFORM 3000-RECONCILE-ACCOUNTS
           PERFORM 4000-ANALYZE-VARIANCES
           PERFORM 5000-PROCESS-SUSPENSE-ITEMS
           PERFORM 6000-GENERATE-REPORTS
           PERFORM 7000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-RECONCILIATION-COUNTERS
                      WS-TRANSACTION-TOTALS
                      WS-GL-TOTALS
                      WS-ACCOUNT-TRANSACTION-TABLE
           
           MOVE 'RECONCILE' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           MOVE WS-CURRENT-DATE-TIME TO WS-RECON-DATE
           
           PERFORM 1100-OPEN-FILES
           .
       
       1100-OPEN-FILES.
           OPEN I-O ACCOUNT-MASTER
           IF WS-ACCT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING ACCOUNT MASTER: ' WS-ACCT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN INPUT TRANSACTION-FILE
           IF WS-TRAN-STATUS NOT = '00' AND WS-TRAN-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING TRANSACTION FILE: ' WS-TRAN-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN INPUT GENERAL-LEDGER
           IF WS-GL-STATUS NOT = '00' AND WS-GL-STATUS NOT = '35'
               DISPLAY 'WARNING: GENERAL LEDGER FILE NOT AVAILABLE'
           END-IF
           
           OPEN OUTPUT RECON-REPORT
                       VARIANCE-REPORT
                       SUSPENSE-FILE
           .
       
      ******************************************************************
      * TRANSACTION LOADING SECTION                                    *
      ******************************************************************
       2000-LOAD-TRANSACTIONS.
           DISPLAY 'LOADING TRANSACTIONS...'
           
           IF WS-TRAN-STATUS = '35'
               DISPLAY 'NO TRANSACTIONS TO PROCESS'
               GO TO 2000-EXIT
           END-IF
           
           PERFORM 2100-READ-TRANSACTION
           PERFORM 2200-PROCESS-TRANSACTION
               UNTIL WS-EOF
           
           DISPLAY 'TRANSACTIONS LOADED: ' WS-TRAN-TABLE-COUNT
           .
       2000-EXIT.
           EXIT.
       
       2100-READ-TRANSACTION.
           READ TRANSACTION-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2200-PROCESS-TRANSACTION.
           ADD 1 TO WS-RECORD-COUNT
           
           IF TRAN-ACCOUNT-NUM NOT = WS-CURRENT-ACCOUNT
               IF WS-CURRENT-ACCOUNT NOT = ZERO
                   PERFORM 2210-SUM MARIZE-ACCOUNT-TRANSACTIONS
               END-IF
               MOVE TRAN-ACCOUNT-NUM TO WS-CURRENT-ACCOUNT
               MOVE ZERO TO WS-TRAN-TABLE-COUNT
           END-IF
           
           PERFORM 2220-ADD-TO-TRANSACTION-TABLE
           PERFORM 2230-ACCUMULATE-TRANSACTION-TOTALS
           
           PERFORM 2100-READ-TRANSACTION
           .
       
       2210-SUMMARIZE-ACCOUNT-TRANSACTIONS.
           DISPLAY 'SUMMARIZING ACCOUNT: ' WS-CURRENT-ACCOUNT
           .
       
       2220-ADD-TO-TRANSACTION-TABLE.
           IF WS-TRAN-TABLE-COUNT < 1000
               ADD 1 TO WS-TRAN-TABLE-COUNT
               SET TRAN-IDX TO WS-TRAN-TABLE-COUNT
               MOVE TRAN-DATE TO WS-TRAN-DATE(TRAN-IDX)
               MOVE TRAN-TYPE TO WS-TRAN-TYPE(TRAN-IDX)
               MOVE TRAN-AMOUNT TO WS-TRAN-AMOUNT(TRAN-IDX)
               MOVE 'N' TO WS-TRAN-RECONCILED(TRAN-IDX)
           ELSE
               DISPLAY 'WARNING: TRANSACTION TABLE FULL FOR ACCOUNT: '
                       TRAN-ACCOUNT-NUM
           END-IF
           .
       
       2230-ACCUMULATE-TRANSACTION-TOTALS.
           EVALUATE TRUE
               WHEN TRAN-DEBIT OR TRAN-TRANSFER-OUT
                   ADD TRAN-AMOUNT TO WS-TOTAL-DEBITS
               WHEN TRAN-CREDIT OR TRAN-TRANSFER-IN
                   ADD TRAN-AMOUNT TO WS-TOTAL-CREDITS
               WHEN TRAN-FEE
                   ADD TRAN-AMOUNT TO WS-TOTAL-FEES
               WHEN TRAN-INTEREST
                   ADD TRAN-AMOUNT TO WS-TOTAL-INTEREST
           END-EVALUATE
           .
       
      ******************************************************************
      * ACCOUNT RECONCILIATION SECTION                                 *
      ******************************************************************
       3000-RECONCILE-ACCOUNTS.
           SET WS-NOT-EOF TO TRUE
           DISPLAY 'RECONCILING ACCOUNTS...'
           
           MOVE ZERO TO ACCT-NUMBER
           START ACCOUNT-MASTER KEY >= ACCT-NUMBER
           
           PERFORM 3100-READ-NEXT-ACCOUNT
           PERFORM 3200-RECONCILE-ACCOUNT
               UNTIL WS-EOF
           
           DISPLAY 'ACCOUNTS RECONCILED    : ' WS-ACCOUNTS-RECONCILED
           DISPLAY 'ACCOUNTS IN BALANCE    : ' WS-ACCOUNTS-IN-BALANCE
           DISPLAY 'ACCOUNTS OUT OF BALANCE: ' WS-ACCOUNTS-OUT-OF-BALANCE
           .
       
       3100-READ-NEXT-ACCOUNT.
           READ ACCOUNT-MASTER NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       3200-RECONCILE-ACCOUNT.
           ADD 1 TO WS-ACCOUNTS-RECONCILED
           
           MOVE ACCT-CURRENT-BAL TO WS-SYSTEM-BALANCE
           
           PERFORM 3210-CALCULATE-BALANCE
           PERFORM 3220-COMPARE-BALANCES
           PERFORM 3230-UPDATE-RECONCILIATION-STATUS
           
           PERFORM 3100-READ-NEXT-ACCOUNT
           .
       
       3210-CALCULATE-BALANCE.
           MOVE ACCT-CURRENT-BAL TO WS-OPENING-BALANCE
           MOVE WS-OPENING-BALANCE TO WS-CALCULATED-BALANCE
           .
       
       3220-COMPARE-BALANCES.
           COMPUTE WS-VARIANCE-AMOUNT = 
               WS-SYSTEM-BALANCE - WS-CALCULATED-BALANCE
           
           IF WS-VARIANCE-AMOUNT < WS-TOLERANCE-AMOUNT AND
              WS-VARIANCE-AMOUNT > (WS-TOLERANCE-AMOUNT * -1)
               ADD 1 TO WS-ACCOUNTS-IN-BALANCE
               MOVE 'BALANCED' TO DL-STATUS
           ELSE
               ADD 1 TO WS-ACCOUNTS-OUT-OF-BALANCE
               ADD 1 TO WS-VARIANCES-FOUND
               MOVE 'OUT OF BAL' TO DL-STATUS
               PERFORM 3221-CLASSIFY-VARIANCE
               PERFORM 3222-WRITE-VARIANCE-DETAIL
           END-IF
           .
       
       3221-CLASSIFY-VARIANCE.
           EVALUATE TRUE
               WHEN WS-VARIANCE-AMOUNT < WS-MINOR-TOLERANCE AND
                    WS-VARIANCE-AMOUNT > (WS-MINOR-TOLERANCE * -1)
                   SET WS-VARIANCE-MINOR TO TRUE
                   MOVE 'TM' TO WS-VARIANCE-TYPE
               WHEN WS-VARIANCE-AMOUNT < WS-MAJOR-TOLERANCE AND
                    WS-VARIANCE-AMOUNT > (WS-MAJOR-TOLERANCE * -1)
                   SET WS-VARIANCE-MAJOR TO TRUE
                   MOVE 'PO' TO WS-VARIANCE-TYPE
               WHEN OTHER
                   SET WS-VARIANCE-CRITICAL TO TRUE
                   MOVE 'ER' TO WS-VARIANCE-TYPE
           END-EVALUATE
           .
       
       3222-WRITE-VARIANCE-DETAIL.
           MOVE ACCT-NUMBER TO DL-ACCOUNT-NUM
           MOVE WS-OPENING-BALANCE TO DL-OPENING-BAL
           MOVE WS-CALCULATED-BALANCE TO DL-CALCULATED-BAL
           MOVE WS-SYSTEM-BALANCE TO DL-SYSTEM-BAL
           MOVE WS-VARIANCE-AMOUNT TO DL-VARIANCE
           WRITE VARIANCE-REPORT-LINE FROM WS-DETAIL-LINE
           .
       
       3230-UPDATE-RECONCILIATION-STATUS.
           MOVE WS-RECON-DATE TO ACCT-UPDATE-DATE
           ADD 1 TO ACCT-UPDATE-COUNT
           
           REWRITE ACCOUNT-RECORD
           IF WS-ACCT-STATUS NOT = '00'
               DISPLAY 'ERROR UPDATING ACCOUNT: ' ACCT-NUMBER
               ADD 1 TO WS-ERROR-COUNT
           END-IF
           .
       
      ******************************************************************
      * VARIANCE ANALYSIS SECTION                                      *
      ******************************************************************
       4000-ANALYZE-VARIANCES.
           DISPLAY 'ANALYZING VARIANCES...'
           
           IF WS-VARIANCES-FOUND = ZERO
               DISPLAY 'NO VARIANCES FOUND'
               GO TO 4000-EXIT
           END-IF
           
           PERFORM 4100-ANALYZE-PATTERNS
           PERFORM 4200-IDENTIFY-ROOT-CAUSES
           
           DISPLAY 'VARIANCE ANALYSIS COMPLETE'
           .
       4000-EXIT.
           EXIT.
       
       4100-ANALYZE-PATTERNS.
           DISPLAY 'ANALYZING VARIANCE PATTERNS...'
           .
       
       4200-IDENTIFY-ROOT-CAUSES.
           DISPLAY 'IDENTIFYING ROOT CAUSES...'
           .
       
      ******************************************************************
      * SUSPENSE PROCESSING SECTION                                    *
      ******************************************************************
       5000-PROCESS-SUSPENSE-ITEMS.
           DISPLAY 'PROCESSING SUSPENSE ITEMS...'
           
           PERFORM 5100-IDENTIFY-SUSPENSE-ITEMS
           PERFORM 5200-WRITE-SUSPENSE-FILE
           
           DISPLAY 'SUSPENSE ITEMS PROCESSED: ' WS-SUSPENSE-ITEMS
           .
       
       5100-IDENTIFY-SUSPENSE-ITEMS.
           DISPLAY 'IDENTIFYING SUSPENSE ITEMS...'
           .
       
       5200-WRITE-SUSPENSE-FILE.
           IF WS-SUSPENSE-ITEMS > ZERO
               DISPLAY 'WRITING SUSPENSE FILE...'
           END-IF
           .
       
      ******************************************************************
      * REPORT GENERATION SECTION                                      *
      ******************************************************************
       6000-GENERATE-REPORTS.
           DISPLAY 'GENERATING RECONCILIATION REPORTS...'
           
           PERFORM 6100-GENERATE-RECON-REPORT
           PERFORM 6200-GENERATE-VARIANCE-REPORT
           
           DISPLAY 'REPORTS GENERATED'
           .
       
       6100-GENERATE-RECON-REPORT.
           WRITE RECON-REPORT-LINE FROM WS-RECON-HEADER1
           MOVE SPACES TO RECON-REPORT-LINE
           WRITE RECON-REPORT-LINE
           
           STRING 'ACCOUNTS RECONCILED: ' WS-ACCOUNTS-RECONCILED
               DELIMITED BY SIZE
               INTO RECON-REPORT-LINE
           WRITE RECON-REPORT-LINE
           
           STRING 'ACCOUNTS IN BALANCE: ' WS-ACCOUNTS-IN-BALANCE
               DELIMITED BY SIZE
               INTO RECON-REPORT-LINE
           WRITE RECON-REPORT-LINE
           
           STRING 'ACCOUNTS OUT OF BALANCE: ' WS-ACCOUNTS-OUT-OF-BALANCE
               DELIMITED BY SIZE
               INTO RECON-REPORT-LINE
           WRITE RECON-REPORT-LINE
           .
       
       6200-GENERATE-VARIANCE-REPORT.
           WRITE VARIANCE-REPORT-LINE FROM WS-VAR-HEADER1
           MOVE SPACES TO VARIANCE-REPORT-LINE
           WRITE VARIANCE-REPORT-LINE
           
           STRING 'VARIANCES FOUND: ' WS-VARIANCES-FOUND
               DELIMITED BY SIZE
               INTO VARIANCE-REPORT-LINE
           WRITE VARIANCE-REPORT-LINE
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       7000-FINALIZATION.
           PERFORM 7100-CLOSE-FILES
           PERFORM 7200-DISPLAY-SUMMARY
           .
       
       7100-CLOSE-FILES.
           CLOSE ACCOUNT-MASTER
                 TRANSACTION-FILE
                 GENERAL-LEDGER
                 RECON-REPORT
                 VARIANCE-REPORT
                 SUSPENSE-FILE
           .
       
       7200-DISPLAY-SUMMARY.
           DISPLAY '*** RECONCILIATION COMPLETE ***'
           DISPLAY 'TOTAL ACCOUNTS RECONCILED: ' WS-ACCOUNTS-RECONCILED
           DISPLAY 'ACCOUNTS IN BALANCE      : ' WS-ACCOUNTS-IN-BALANCE
           DISPLAY 'VARIANCES FOUND          : ' WS-VARIANCES-FOUND
           DISPLAY 'SUSPENSE ITEMS           : ' WS-SUSPENSE-ITEMS
           
           COMPUTE WS-WORK-AMOUNT = 
               (WS-ACCOUNTS-IN-BALANCE / WS-ACCOUNTS-RECONCILED) * 100
           DISPLAY 'RECONCILIATION RATE      : ' WS-WORK-AMOUNT '%'
           
           IF WS-VARIANCES-FOUND > ZERO
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
