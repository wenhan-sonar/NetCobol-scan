       IDENTIFICATION DIVISION.
       PROGRAM-ID. BATCHTRN.
      ******************************************************************
      * PROGRAM NAME: BATCHTRN                                         *
      * DESCRIPTION:  BATCH TRANSACTION PROCESSING SYSTEM              *
      *               PROCESSES DAILY TRANSACTION BATCHES              *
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
           SELECT BATCH-INPUT-FILE
               ASSIGN TO "BATCHIN"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-BATCH-INPUT-STATUS.
           
           SELECT TRANSACTION-OUTPUT-FILE
               ASSIGN TO "TRANOUT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-TRAN-OUTPUT-STATUS.
           
           SELECT BATCH-CONTROL-FILE
               ASSIGN TO "BATCHCTL"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-CONTROL-STATUS.
           
           SELECT EXCEPTION-REPORT-FILE
               ASSIGN TO "EXCEPRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-EXCEPTION-STATUS.
           
           SELECT RECONCILIATION-FILE
               ASSIGN TO "RECONFILE"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-RECON-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  BATCH-INPUT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 300 CHARACTERS.
       01  BATCH-INPUT-RECORD.
           05  BATCH-RECORD-TYPE           PIC X(02).
               88  BATCH-HEADER            VALUE 'BH'.
               88  BATCH-DETAIL            VALUE 'BD'.
               88  BATCH-TRAILER           VALUE 'BT'.
           05  BATCH-HEADER-DATA.
               10  BH-BATCH-ID             PIC X(10).
               10  BH-BATCH-DATE.
                   15  BH-BATCH-YEAR       PIC 9(04).
                   15  BH-BATCH-MONTH      PIC 9(02).
                   15  BH-BATCH-DAY        PIC 9(02).
               10  BH-BATCH-TIME.
                   15  BH-BATCH-HOUR       PIC 9(02).
                   15  BH-BATCH-MIN        PIC 9(02).
                   15  BH-BATCH-SEC        PIC 9(02).
               10  BH-ORIGINATOR           PIC X(30).
               10  BH-TOTAL-RECORDS        PIC 9(09).
               10  BH-TOTAL-AMOUNT         PIC S9(13)V99.
               10  BH-PRIORITY-CODE        PIC X(01).
                   88  BH-HIGH-PRIORITY    VALUE 'H'.
                   88  BH-NORMAL-PRIORITY  VALUE 'N'.
                   88  BH-LOW-PRIORITY     VALUE 'L'.
               10  BH-PROCESS-DATE.
                   15  BH-PROC-YEAR        PIC 9(04).
                   15  BH-PROC-MONTH       PIC 9(02).
                   15  BH-PROC-DAY         PIC 9(02).
               10  FILLER                  PIC X(206).
           05  BATCH-DETAIL-DATA.
               10  BD-SEQUENCE-NUM         PIC 9(09).
               10  BD-ACCOUNT-FROM         PIC 9(12).
               10  BD-ACCOUNT-TO           PIC 9(12).
               10  BD-TRANS-CODE           PIC X(03).
               10  BD-TRANS-AMOUNT         PIC S9(11)V99.
               10  BD-TRANS-DATE.
                   15  BD-TRANS-YEAR       PIC 9(04).
                   15  BD-TRANS-MONTH      PIC 9(02).
                   15  BD-TRANS-DAY        PIC 9(02).
               10  BD-EFFECTIVE-DATE.
                   15  BD-EFF-YEAR         PIC 9(04).
                   15  BD-EFF-MONTH        PIC 9(02).
                   15  BD-EFF-DAY          PIC 9(02).
               10  BD-DESCRIPTION          PIC X(50).
               10  BD-REFERENCE-1          PIC X(20).
               10  BD-REFERENCE-2          PIC X(20).
               10  BD-ORIGINATOR-ID        PIC X(10).
               10  BD-BENEFICIARY-NAME     PIC X(40).
               10  BD-PAYMENT-TYPE         PIC X(02).
               10  BD-STATUS-CODE          PIC X(01).
               10  FILLER                  PIC X(80).
           05  BATCH-TRAILER-DATA.
               10  BT-BATCH-ID             PIC X(10).
               10  BT-RECORD-COUNT         PIC 9(09).
               10  BT-HASH-TOTAL           PIC 9(15).
               10  BT-DEBIT-TOTAL          PIC S9(13)V99.
               10  BT-CREDIT-TOTAL         PIC S9(13)V99.
               10  BT-NET-TOTAL            PIC S9(13)V99.
               10  FILLER                  PIC X(226).
       
       FD  TRANSACTION-OUTPUT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  TRANSACTION-OUTPUT-RECORD.
           05  TO-ACCOUNT-NUMBER           PIC 9(12).
           05  TO-TRANS-TYPE               PIC X(02).
           05  TO-TRANS-AMOUNT             PIC S9(11)V99.
           05  TO-TRANS-DATE               PIC X(08).
           05  TO-EFFECTIVE-DATE           PIC X(08).
           05  TO-DESCRIPTION              PIC X(50).
           05  TO-REFERENCE-NUM            PIC X(20).
           05  TO-TARGET-ACCOUNT           PIC 9(12).
           05  TO-USER-ID                  PIC X(08).
           05  TO-BRANCH-CODE              PIC X(04).
           05  TO-BATCH-ID                 PIC X(10).
           05  TO-SEQUENCE                 PIC 9(09).
           05  TO-STATUS                   PIC X(10).
           05  FILLER                      PIC X(26).
       
       FD  BATCH-CONTROL-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 250 CHARACTERS.
       01  BATCH-CONTROL-RECORD.
           05  BC-BATCH-ID                 PIC X(10).
           05  BC-BATCH-DATE               PIC X(08).
           05  BC-ORIGINATOR               PIC X(30).
           05  BC-STATUS                   PIC X(10).
               88  BC-PENDING              VALUE 'PENDING'.
               88  BC-PROCESSING           VALUE 'PROCESSING'.
               88  BC-COMPLETED            VALUE 'COMPLETED'.
               88  BC-FAILED               VALUE 'FAILED'.
               88  BC-SUSPENDED            VALUE 'SUSPENDED'.
           05  BC-TOTAL-INPUT-RECS         PIC 9(09).
           05  BC-TOTAL-PROCESSED          PIC 9(09).
           05  BC-TOTAL-ACCEPTED           PIC 9(09).
           05  BC-TOTAL-REJECTED           PIC 9(09).
           05  BC-INPUT-AMOUNT             PIC S9(13)V99.
           05  BC-PROCESSED-AMOUNT         PIC S9(13)V99.
           05  BC-START-TIME               PIC X(14).
           05  BC-END-TIME                 PIC X(14).
           05  BC-OPERATOR-ID              PIC X(08).
           05  BC-ERROR-CODE               PIC X(04).
           05  BC-ERROR-MESSAGE            PIC X(80).
           05  FILLER                      PIC X(40).
       
       FD  EXCEPTION-REPORT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  EXCEPTION-REPORT-RECORD         PIC X(132).
       
       FD  RECONCILIATION-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 180 CHARACTERS.
       01  RECONCILIATION-RECORD.
           05  RC-BATCH-ID                 PIC X(10).
           05  RC-RECON-DATE               PIC X(08).
           05  RC-INPUT-COUNT              PIC 9(09).
           05  RC-OUTPUT-COUNT             PIC 9(09).
           05  RC-VARIANCE-COUNT           PIC S9(07).
           05  RC-INPUT-AMOUNT             PIC S9(13)V99 COMP-3.
           05  RC-OUTPUT-AMOUNT            PIC S9(13)V99 COMP-3.
           05  RC-VARIANCE-AMOUNT          PIC S9(13)V99 COMP-3.
           05  RC-HASH-INPUT               PIC 9(15).
           05  RC-HASH-OUTPUT              PIC 9(15).
           05  RC-RECON-STATUS             PIC X(10).
           05  RC-RECON-USER               PIC X(08).
           05  FILLER                      PIC X(60).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-BATCH-INPUT-STATUS       PIC X(02) VALUE SPACES.
           05  WS-TRAN-OUTPUT-STATUS       PIC X(02) VALUE SPACES.
           05  WS-CONTROL-STATUS           PIC X(02) VALUE SPACES.
           05  WS-EXCEPTION-STATUS         PIC X(02) VALUE SPACES.
           05  WS-RECON-STATUS             PIC X(02) VALUE SPACES.
       
       01  WS-BATCH-WORK-AREA.
           05  WS-CURRENT-BATCH-ID         PIC X(10) VALUE SPACES.
           05  WS-BATCH-HEADER-FLAG        PIC X(01) VALUE 'N'.
               88  WS-BATCH-HEADER-READ    VALUE 'Y'.
               88  WS-NO-BATCH-HEADER      VALUE 'N'.
           05  WS-BATCH-TRAILER-FLAG       PIC X(01) VALUE 'N'.
               88  WS-BATCH-TRAILER-READ   VALUE 'Y'.
               88  WS-NO-BATCH-TRAILER     VALUE 'N'.
           05  WS-BATCH-STATUS             PIC X(10) VALUE SPACES.
       
       01  WS-BATCH-COUNTERS.
           05  WS-INPUT-RECORD-COUNT       PIC 9(09) COMP VALUE ZERO.
           05  WS-DETAIL-RECORD-COUNT      PIC 9(09) COMP VALUE ZERO.
           05  WS-OUTPUT-RECORD-COUNT      PIC 9(09) COMP VALUE ZERO.
           05  WS-ACCEPTED-COUNT           PIC 9(09) COMP VALUE ZERO.
           05  WS-REJECTED-COUNT           PIC 9(07) COMP VALUE ZERO.
           05  WS-DUPLICATE-COUNT          PIC 9(07) COMP VALUE ZERO.
           05  WS-SEQUENCE-ERROR-COUNT     PIC 9(05) COMP VALUE ZERO.
       
       01  WS-BATCH-AMOUNTS.
           05  WS-INPUT-AMOUNT-TOTAL       PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-PROCESSED-AMOUNT-TOTAL   PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-DEBIT-AMOUNT-TOTAL       PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-CREDIT-AMOUNT-TOTAL      PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-VARIANCE-AMOUNT          PIC S9(13)V99 COMP-3 VALUE ZERO.
       
       01  WS-HASH-TOTALS.
           05  WS-HASH-TOTAL-CALC          PIC 9(15) COMP VALUE ZERO.
           05  WS-HASH-TOTAL-EXPECTED      PIC 9(15) COMP VALUE ZERO.
           05  WS-HASH-VARIANCE            PIC S9(15) COMP VALUE ZERO.
       
       01  WS-VALIDATION-WORK.
           05  WS-SEQUENCE-CHECK           PIC 9(09) VALUE ZERO.
           05  WS-PREV-SEQUENCE            PIC 9(09) VALUE ZERO.
           05  WS-DATE-CHECK               PIC 9(08).
           05  WS-AMOUNT-CHECK             PIC S9(11)V99 COMP-3.
       
       01  WS-EXCEPTION-REPORT-HEADER.
           05  FILLER                      PIC X(55) VALUE
               '*** BATCH TRANSACTION PROCESSING EXCEPTION REPORT ***'.
           05  FILLER                      PIC X(77) VALUE SPACES.
       
       01  WS-EXCEPTION-HEADER2.
           05  FILLER                      PIC X(10) VALUE 'BATCH ID: '.
           05  EXC-HDR-BATCH-ID            PIC X(10).
           05  FILLER                      PIC X(15) VALUE '   BATCH DATE: '.
           05  EXC-HDR-BATCH-DATE          PIC X(08).
           05  FILLER                      PIC X(89) VALUE SPACES.
       
       01  WS-EXCEPTION-DETAIL-LINE.
           05  EXC-SEQUENCE                PIC Z(8)9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  EXC-ACCOUNT                 PIC Z(11)9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  EXC-AMOUNT                  PIC $$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  EXC-ERROR-CODE              PIC X(04).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  EXC-ERROR-MESSAGE           PIC X(70).
           05  FILLER                      PIC X(10) VALUE SPACES.
       
       01  WS-SUMMARY-REPORT-LINE.
           05  SUMM-LABEL                  PIC X(35).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  SUMM-COUNT                  PIC ZZZ,ZZZ,ZZ9.
           05  FILLER                      PIC X(05) VALUE SPACES.
           05  SUMM-AMOUNT                 PIC $$$,$$$,$$$,$$9.99-.
           05  FILLER                      PIC X(50) VALUE SPACES.
       
       01  WS-RECON-WORK-AREA.
           05  WS-RECON-STATUS-CODE        PIC X(10).
               88  WS-RECON-BALANCED       VALUE 'BALANCED'.
               88  WS-RECON-OUT-OF-BAL     VALUE 'OUT-OF-BAL'.
           05  WS-RECON-COUNT-OK           PIC X(01) VALUE 'Y'.
               88  WS-COUNTS-MATCH         VALUE 'Y'.
               88  WS-COUNTS-DIFFER        VALUE 'N'.
           05  WS-RECON-AMOUNT-OK          PIC X(01) VALUE 'Y'.
               88  WS-AMOUNTS-MATCH        VALUE 'Y'.
               88  WS-AMOUNTS-DIFFER       VALUE 'N'.
           05  WS-RECON-HASH-OK            PIC X(01) VALUE 'Y'.
               88  WS-HASH-MATCH           VALUE 'Y'.
               88  WS-HASH-DIFFER          VALUE 'N'.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'BATCHTRN'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
           05  WS-MAX-BATCH-AMOUNT         PIC 9(13)V99 COMP-3 
               VALUE 99999999999.99.
           05  WS-MAX-TRAN-AMOUNT          PIC 9(11)V99 COMP-3 
               VALUE 9999999.99.
       
       01  WS-TRANSACTION-CODES.
           05  WS-TRANS-CODE-TABLE.
               10  FILLER                  PIC X(03) VALUE 'DBT'.
               10  FILLER                  PIC X(03) VALUE 'CRD'.
               10  FILLER                  PIC X(03) VALUE 'TRF'.
               10  FILLER                  PIC X(03) VALUE 'FEE'.
               10  FILLER                  PIC X(03) VALUE 'INT'.
               10  FILLER                  PIC X(03) VALUE 'ADJ'.
               10  FILLER                  PIC X(03) VALUE 'RVS'.
               10  FILLER                  PIC X(03) VALUE 'CHG'.
           05  WS-TRANS-CODE-ARRAY REDEFINES WS-TRANS-CODE-TABLE.
               10  WS-TRANS-CODE           PIC X(03) OCCURS 8 TIMES.
       
       01  WS-PAYMENT-TYPES.
           05  WS-PAYMENT-TYPE-TABLE.
               10  FILLER                  PIC X(02) VALUE 'CH'.
               10  FILLER                  PIC X(02) VALUE 'WR'.
               10  FILLER                  PIC X(02) VALUE 'AC'.
               10  FILLER                  PIC X(02) VALUE 'CC'.
               10  FILLER                  PIC X(02) VALUE 'DB'.
               10  FILLER                  PIC X(02) VALUE 'EF'.
           05  WS-PAYMENT-TYPE-ARRAY REDEFINES WS-PAYMENT-TYPE-TABLE.
               10  WS-PAYMENT-TYPE         PIC X(02) OCCURS 6 TIMES.
       
       01  WS-DATE-TIME-FIELDS.
           05  WS-PROCESS-START-TIME.
               10  WS-START-YEAR           PIC 9(04).
               10  WS-START-MONTH          PIC 9(02).
               10  WS-START-DAY            PIC 9(02).
               10  WS-START-HOUR           PIC 9(02).
               10  WS-START-MINUTE         PIC 9(02).
               10  WS-START-SECOND         PIC 9(02).
           05  WS-PROCESS-END-TIME.
               10  WS-END-YEAR             PIC 9(04).
               10  WS-END-MONTH            PIC 9(02).
               10  WS-END-DAY              PIC 9(02).
               10  WS-END-HOUR             PIC 9(02).
               10  WS-END-MINUTE           PIC 9(02).
               10  WS-END-SECOND           PIC 9(02).
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-PROCESS-BATCH
           PERFORM 3000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-BATCH-COUNTERS
                      WS-BATCH-AMOUNTS
                      WS-HASH-TOTALS
           
           MOVE 'BATCHTRN' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           MOVE WS-CURRENT-DATE-TIME TO WS-PROCESS-START-TIME
           
           PERFORM 1100-OPEN-FILES
           PERFORM 1200-WRITE-REPORT-HEADERS
           .
       
       1100-OPEN-FILES.
           OPEN INPUT BATCH-INPUT-FILE
           IF WS-BATCH-INPUT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING BATCH INPUT FILE: '
                       WS-BATCH-INPUT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT TRANSACTION-OUTPUT-FILE
           IF WS-TRAN-OUTPUT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING TRANSACTION OUTPUT FILE: '
                       WS-TRAN-OUTPUT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT BATCH-CONTROL-FILE
           IF WS-CONTROL-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING BATCH CONTROL FILE: '
                       WS-CONTROL-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT EXCEPTION-REPORT-FILE
           IF WS-EXCEPTION-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING EXCEPTION REPORT FILE: '
                       WS-EXCEPTION-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT RECONCILIATION-FILE
           IF WS-RECON-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING RECONCILIATION FILE: '
                       WS-RECON-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           .
       
       1200-WRITE-REPORT-HEADERS.
           WRITE EXCEPTION-REPORT-RECORD FROM WS-EXCEPTION-REPORT-HEADER
           MOVE SPACES TO EXCEPTION-REPORT-RECORD
           WRITE EXCEPTION-REPORT-RECORD
           .
       
      ******************************************************************
      * BATCH PROCESSING SECTION                                       *
      ******************************************************************
       2000-PROCESS-BATCH.
           PERFORM 2100-READ-BATCH-HEADER
           IF WS-BATCH-HEADER-READ
               PERFORM 2200-PROCESS-BATCH-DETAILS
                   UNTIL WS-EOF OR WS-BATCH-TRAILER-READ
               PERFORM 2300-PROCESS-BATCH-TRAILER
               PERFORM 2400-RECONCILE-BATCH
           ELSE
               DISPLAY 'ERROR: BATCH HEADER NOT FOUND'
               MOVE 'FAILED' TO WS-BATCH-STATUS
           END-IF
           .
       
       2100-READ-BATCH-HEADER.
           READ BATCH-INPUT-FILE
               AT END
                   SET WS-EOF TO TRUE
                   DISPLAY 'ERROR: EMPTY BATCH INPUT FILE'
               NOT AT END
                   ADD 1 TO WS-INPUT-RECORD-COUNT
                   IF BATCH-HEADER
                       SET WS-BATCH-HEADER-READ TO TRUE
                       MOVE BH-BATCH-ID TO WS-CURRENT-BATCH-ID
                       MOVE BH-BATCH-ID TO EXC-HDR-BATCH-ID
                       MOVE BH-BATCH-DATE TO EXC-HDR-BATCH-DATE
                       WRITE EXCEPTION-REPORT-RECORD FROM
                           WS-EXCEPTION-HEADER2
                       MOVE SPACES TO EXCEPTION-REPORT-RECORD
                       WRITE EXCEPTION-REPORT-RECORD
                       PERFORM 2110-VALIDATE-BATCH-HEADER
                   ELSE
                       DISPLAY 'ERROR: FIRST RECORD NOT BATCH HEADER'
                       SET WS-EOF TO TRUE
                   END-IF
           END-READ
           .
       
       2110-VALIDATE-BATCH-HEADER.
           IF BH-BATCH-ID = SPACES
               MOVE '1001' TO WS-ERROR-CODE
               MOVE 'INVALID BATCH ID' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           
           IF BH-TOTAL-RECORDS = ZERO
               MOVE '1002' TO WS-ERROR-CODE
               MOVE 'BATCH HEADER RECORD COUNT IS ZERO' 
                   TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           
           IF BH-TOTAL-AMOUNT > WS-MAX-BATCH-AMOUNT
               MOVE '1003' TO WS-ERROR-CODE
               MOVE 'BATCH AMOUNT EXCEEDS MAXIMUM' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           .
       
       2200-PROCESS-BATCH-DETAILS.
           PERFORM 2210-READ-NEXT-RECORD
           IF NOT WS-EOF AND BATCH-DETAIL
               PERFORM 2220-VALIDATE-BATCH-DETAIL
               IF WS-VALID-DATA
                   PERFORM 2230-PROCESS-DETAIL-RECORD
               ELSE
                   ADD 1 TO WS-REJECTED-COUNT
               END-IF
           END-IF
           .
       
       2210-READ-NEXT-RECORD.
           READ BATCH-INPUT-FILE
               AT END
                   SET WS-EOF TO TRUE
               NOT AT END
                   ADD 1 TO WS-INPUT-RECORD-COUNT
                   IF BATCH-TRAILER
                       SET WS-BATCH-TRAILER-READ TO TRUE
                   END-IF
           END-READ
           .
       
       2220-VALIDATE-BATCH-DETAIL.
           SET WS-VALID-DATA TO TRUE
           ADD 1 TO WS-DETAIL-RECORD-COUNT
           
           IF BD-SEQUENCE-NUM NOT > WS-PREV-SEQUENCE
               SET WS-INVALID-DATA TO TRUE
               MOVE '2001' TO WS-ERROR-CODE
               MOVE 'SEQUENCE NUMBER OUT OF ORDER' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
               ADD 1 TO WS-SEQUENCE-ERROR-COUNT
           END-IF
           MOVE BD-SEQUENCE-NUM TO WS-PREV-SEQUENCE
           
           IF BD-ACCOUNT-FROM = ZERO
               SET WS-INVALID-DATA TO TRUE
               MOVE '2002' TO WS-ERROR-CODE
               MOVE 'INVALID ACCOUNT NUMBER' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           
           IF BD-TRANS-AMOUNT = ZERO OR
              BD-TRANS-AMOUNT > WS-MAX-TRAN-AMOUNT
               SET WS-INVALID-DATA TO TRUE
               MOVE '2003' TO WS-ERROR-CODE
               MOVE 'INVALID TRANSACTION AMOUNT' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           
           PERFORM 2221-VALIDATE-TRANSACTION-CODE
           PERFORM 2222-VALIDATE-PAYMENT-TYPE
           PERFORM 2223-VALIDATE-DATES
           .
       
       2221-VALIDATE-TRANSACTION-CODE.
           PERFORM VARYING WS-WORK-INDEX FROM 1 BY 1
               UNTIL WS-WORK-INDEX > 8
               IF BD-TRANS-CODE = WS-TRANS-CODE(WS-WORK-INDEX)
                   EXIT PERFORM
               END-IF
           END-PERFORM
           
           IF WS-WORK-INDEX > 8
               SET WS-INVALID-DATA TO TRUE
               MOVE '2004' TO WS-ERROR-CODE
               MOVE 'INVALID TRANSACTION CODE' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           .
       
       2222-VALIDATE-PAYMENT-TYPE.
           IF BD-PAYMENT-TYPE NOT = SPACES
               PERFORM VARYING WS-WORK-INDEX FROM 1 BY 1
                   UNTIL WS-WORK-INDEX > 6
                   IF BD-PAYMENT-TYPE = WS-PAYMENT-TYPE(WS-WORK-INDEX)
                       EXIT PERFORM
                   END-IF
               END-PERFORM
               
               IF WS-WORK-INDEX > 6
                   SET WS-INVALID-DATA TO TRUE
                   MOVE '2005' TO WS-ERROR-CODE
                   MOVE 'INVALID PAYMENT TYPE' TO WS-ERROR-TEXT
                   PERFORM 2900-WRITE-EXCEPTION
               END-IF
           END-IF
           .
       
       2223-VALIDATE-DATES.
           MOVE BD-TRANS-DATE TO WS-DATE-CHECK
           IF WS-DATE-CHECK NOT NUMERIC
               SET WS-INVALID-DATA TO TRUE
               MOVE '2006' TO WS-ERROR-CODE
               MOVE 'INVALID TRANSACTION DATE' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           
           IF BD-EFF-YEAR < WS-CURR-YEAR OR
              (BD-EFF-YEAR = WS-CURR-YEAR AND
               BD-EFF-MONTH < WS-CURR-MONTH)
               SET WS-INVALID-DATA TO TRUE
               MOVE '2007' TO WS-ERROR-CODE
               MOVE 'EFFECTIVE DATE IN PAST' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           .
       
       2230-PROCESS-DETAIL-RECORD.
           INITIALIZE TRANSACTION-OUTPUT-RECORD
           
           MOVE BD-ACCOUNT-FROM TO TO-ACCOUNT-NUMBER
           
           EVALUATE BD-TRANS-CODE
               WHEN 'DBT'
                   MOVE 'DB' TO TO-TRANS-TYPE
                   ADD BD-TRANS-AMOUNT TO WS-DEBIT-AMOUNT-TOTAL
               WHEN 'CRD'
                   MOVE 'CR' TO TO-TRANS-TYPE
                   ADD BD-TRANS-AMOUNT TO WS-CREDIT-AMOUNT-TOTAL
               WHEN 'TRF'
                   MOVE 'TR' TO TO-TRANS-TYPE
                   MOVE BD-ACCOUNT-TO TO TO-TARGET-ACCOUNT
               WHEN 'FEE'
                   MOVE 'FE' TO TO-TRANS-TYPE
               WHEN 'INT'
                   MOVE 'IN' TO TO-TRANS-TYPE
               WHEN OTHER
                   MOVE BD-TRANS-CODE TO TO-TRANS-TYPE
           END-EVALUATE
           
           MOVE BD-TRANS-AMOUNT TO TO-TRANS-AMOUNT
           MOVE BD-TRANS-DATE TO TO-TRANS-DATE
           MOVE BD-EFFECTIVE-DATE TO TO-EFFECTIVE-DATE
           MOVE BD-DESCRIPTION TO TO-DESCRIPTION
           MOVE BD-REFERENCE-1 TO TO-REFERENCE-NUM
           MOVE BD-ORIGINATOR-ID TO TO-USER-ID
           MOVE BH-BATCH-ID TO TO-BATCH-ID
           MOVE BD-SEQUENCE-NUM TO TO-SEQUENCE
           MOVE 'ACCEPTED' TO TO-STATUS
           
           WRITE TRANSACTION-OUTPUT-RECORD
           
           ADD 1 TO WS-OUTPUT-RECORD-COUNT
           ADD 1 TO WS-ACCEPTED-COUNT
           ADD BD-TRANS-AMOUNT TO WS-PROCESSED-AMOUNT-TOTAL
           ADD BD-ACCOUNT-FROM TO WS-HASH-TOTAL-CALC
           .
       
       2300-PROCESS-BATCH-TRAILER.
           IF WS-BATCH-TRAILER-READ
               PERFORM 2310-VALIDATE-BATCH-TRAILER
           ELSE
               MOVE '3001' TO WS-ERROR-CODE
               MOVE 'BATCH TRAILER MISSING' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           .
       
       2310-VALIDATE-BATCH-TRAILER.
           IF BT-BATCH-ID NOT = WS-CURRENT-BATCH-ID
               MOVE '3002' TO WS-ERROR-CODE
               MOVE 'BATCH ID MISMATCH IN TRAILER' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           
           IF BT-RECORD-COUNT NOT = WS-DETAIL-RECORD-COUNT
               MOVE '3003' TO WS-ERROR-CODE
               MOVE 'RECORD COUNT MISMATCH' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           
           MOVE BT-HASH-TOTAL TO WS-HASH-TOTAL-EXPECTED
           IF WS-HASH-TOTAL-CALC NOT = WS-HASH-TOTAL-EXPECTED
               COMPUTE WS-HASH-VARIANCE = 
                   WS-HASH-TOTAL-CALC - WS-HASH-TOTAL-EXPECTED
               MOVE '3004' TO WS-ERROR-CODE
               MOVE 'HASH TOTAL MISMATCH' TO WS-ERROR-TEXT
               PERFORM 2900-WRITE-EXCEPTION
           END-IF
           .
       
       2400-RECONCILE-BATCH.
           INITIALIZE RECONCILIATION-RECORD
           
           MOVE WS-CURRENT-BATCH-ID TO RC-BATCH-ID
           MOVE WS-CURRENT-DATE-TIME TO RC-RECON-DATE
           MOVE WS-DETAIL-RECORD-COUNT TO RC-INPUT-COUNT
           MOVE WS-ACCEPTED-COUNT TO RC-OUTPUT-COUNT
           COMPUTE RC-VARIANCE-COUNT = 
               RC-INPUT-COUNT - RC-OUTPUT-COUNT
           
           MOVE WS-INPUT-AMOUNT-TOTAL TO RC-INPUT-AMOUNT
           MOVE WS-PROCESSED-AMOUNT-TOTAL TO RC-OUTPUT-AMOUNT
           COMPUTE RC-VARIANCE-AMOUNT = 
               RC-INPUT-AMOUNT - RC-OUTPUT-AMOUNT
           
           MOVE WS-HASH-TOTAL-EXPECTED TO RC-HASH-INPUT
           MOVE WS-HASH-TOTAL-CALC TO RC-HASH-OUTPUT
           
           IF RC-VARIANCE-COUNT = ZERO AND
              RC-VARIANCE-AMOUNT = ZERO AND
              WS-HASH-VARIANCE = ZERO
               MOVE 'BALANCED' TO RC-RECON-STATUS
           ELSE
               MOVE 'OUT-OF-BAL' TO RC-RECON-STATUS
           END-IF
           
           MOVE 'SYSTEM' TO RC-RECON-USER
           
           WRITE RECONCILIATION-RECORD
           .
       
       2900-WRITE-EXCEPTION.
           IF BATCH-DETAIL
               MOVE BD-SEQUENCE-NUM TO EXC-SEQUENCE
               MOVE BD-ACCOUNT-FROM TO EXC-ACCOUNT
               MOVE BD-TRANS-AMOUNT TO EXC-AMOUNT
           ELSE
               MOVE ZERO TO EXC-SEQUENCE
               MOVE ZERO TO EXC-ACCOUNT
               MOVE ZERO TO EXC-AMOUNT
           END-IF
           
           MOVE WS-ERROR-CODE TO EXC-ERROR-CODE
           MOVE WS-ERROR-TEXT TO EXC-ERROR-MESSAGE
           WRITE EXCEPTION-REPORT-RECORD FROM WS-EXCEPTION-DETAIL-LINE
           ADD 1 TO WS-ERROR-COUNT
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       3000-FINALIZATION.
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           MOVE WS-CURRENT-DATE-TIME TO WS-PROCESS-END-TIME
           
           PERFORM 3100-WRITE-BATCH-CONTROL
           PERFORM 3200-WRITE-SUMMARY-REPORT
           PERFORM 3300-CLOSE-FILES
           PERFORM 3400-DISPLAY-FINAL-RESULTS
           .
       
       3100-WRITE-BATCH-CONTROL.
           INITIALIZE BATCH-CONTROL-RECORD
           
           MOVE WS-CURRENT-BATCH-ID TO BC-BATCH-ID
           MOVE WS-CURRENT-DATE-TIME TO BC-BATCH-DATE
           IF WS-BATCH-HEADER-READ
               MOVE BH-ORIGINATOR TO BC-ORIGINATOR
           END-IF
           
           IF WS-ERROR-COUNT = ZERO AND WS-REJECTED-COUNT = ZERO
               MOVE 'COMPLETED' TO BC-STATUS
           ELSE IF WS-REJECTED-COUNT > ZERO
               MOVE 'COMPLETED' TO BC-STATUS
           ELSE
               MOVE 'FAILED' TO BC-STATUS
           END-IF
           
           MOVE WS-DETAIL-RECORD-COUNT TO BC-TOTAL-INPUT-RECS
           MOVE WS-OUTPUT-RECORD-COUNT TO BC-TOTAL-PROCESSED
           MOVE WS-ACCEPTED-COUNT TO BC-TOTAL-ACCEPTED
           MOVE WS-REJECTED-COUNT TO BC-TOTAL-REJECTED
           MOVE WS-INPUT-AMOUNT-TOTAL TO BC-INPUT-AMOUNT
           MOVE WS-PROCESSED-AMOUNT-TOTAL TO BC-PROCESSED-AMOUNT
           MOVE WS-PROCESS-START-TIME TO BC-START-TIME
           MOVE WS-PROCESS-END-TIME TO BC-END-TIME
           MOVE 'SYSTEM' TO BC-OPERATOR-ID
           
           WRITE BATCH-CONTROL-RECORD
           .
       
       3200-WRITE-SUMMARY-REPORT.
           MOVE SPACES TO EXCEPTION-REPORT-RECORD
           WRITE EXCEPTION-REPORT-RECORD
           MOVE ALL '=' TO EXCEPTION-REPORT-RECORD
           WRITE EXCEPTION-REPORT-RECORD
           MOVE '*** BATCH PROCESSING SUMMARY ***' 
               TO EXCEPTION-REPORT-RECORD
           WRITE EXCEPTION-REPORT-RECORD
           MOVE SPACES TO EXCEPTION-REPORT-RECORD
           WRITE EXCEPTION-REPORT-RECORD
           
           MOVE 'TOTAL INPUT RECORDS:' TO SUMM-LABEL
           MOVE WS-INPUT-RECORD-COUNT TO SUMM-COUNT
           MOVE ZERO TO SUMM-AMOUNT
           WRITE EXCEPTION-REPORT-RECORD FROM WS-SUMMARY-REPORT-LINE
           
           MOVE 'DETAIL RECORDS:' TO SUMM-LABEL
           MOVE WS-DETAIL-RECORD-COUNT TO SUMM-COUNT
           MOVE ZERO TO SUMM-AMOUNT
           WRITE EXCEPTION-REPORT-RECORD FROM WS-SUMMARY-REPORT-LINE
           
           MOVE 'RECORDS ACCEPTED:' TO SUMM-LABEL
           MOVE WS-ACCEPTED-COUNT TO SUMM-COUNT
           MOVE WS-PROCESSED-AMOUNT-TOTAL TO SUMM-AMOUNT
           WRITE EXCEPTION-REPORT-RECORD FROM WS-SUMMARY-REPORT-LINE
           
           MOVE 'RECORDS REJECTED:' TO SUMM-LABEL
           MOVE WS-REJECTED-COUNT TO SUMM-COUNT
           MOVE ZERO TO SUMM-AMOUNT
           WRITE EXCEPTION-REPORT-RECORD FROM WS-SUMMARY-REPORT-LINE
           
           MOVE 'TOTAL DEBITS:' TO SUMM-LABEL
           MOVE ZERO TO SUMM-COUNT
           MOVE WS-DEBIT-AMOUNT-TOTAL TO SUMM-AMOUNT
           WRITE EXCEPTION-REPORT-RECORD FROM WS-SUMMARY-REPORT-LINE
           
           MOVE 'TOTAL CREDITS:' TO SUMM-LABEL
           MOVE ZERO TO SUMM-COUNT
           MOVE WS-CREDIT-AMOUNT-TOTAL TO SUMM-AMOUNT
           WRITE EXCEPTION-REPORT-RECORD FROM WS-SUMMARY-REPORT-LINE
           
           MOVE 'TOTAL EXCEPTIONS:' TO SUMM-LABEL
           MOVE WS-ERROR-COUNT TO SUMM-COUNT
           MOVE ZERO TO SUMM-AMOUNT
           WRITE EXCEPTION-REPORT-RECORD FROM WS-SUMMARY-REPORT-LINE
           .
       
       3300-CLOSE-FILES.
           CLOSE BATCH-INPUT-FILE
                 TRANSACTION-OUTPUT-FILE
                 BATCH-CONTROL-FILE
                 EXCEPTION-REPORT-FILE
                 RECONCILIATION-FILE
           .
       
       3400-DISPLAY-FINAL-RESULTS.
           DISPLAY '*** BATCH TRANSACTION PROCESSING COMPLETE ***'
           DISPLAY 'BATCH ID              : ' WS-CURRENT-BATCH-ID
           DISPLAY 'TOTAL INPUT RECORDS   : ' WS-INPUT-RECORD-COUNT
           DISPLAY 'DETAIL RECORDS        : ' WS-DETAIL-RECORD-COUNT
           DISPLAY 'RECORDS ACCEPTED      : ' WS-ACCEPTED-COUNT
           DISPLAY 'RECORDS REJECTED      : ' WS-REJECTED-COUNT
           DISPLAY 'TOTAL EXCEPTIONS      : ' WS-ERROR-COUNT
           DISPLAY 'PROCESSED AMOUNT      : ' WS-PROCESSED-AMOUNT-TOTAL
           
           IF WS-REJECTED-COUNT > ZERO OR WS-ERROR-COUNT > ZERO
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
