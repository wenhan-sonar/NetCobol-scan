       IDENTIFICATION DIVISION.
       PROGRAM-ID. RPGEN001.
      ******************************************************************
      * PROGRAM NAME: RPGEN001                                         *
      * DESCRIPTION:  COMPREHENSIVE REPORTING SYSTEM                   *
      *               GENERATES VARIOUS BUSINESS REPORTS               *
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
           SELECT CUSTOMER-INPUT-FILE
               ASSIGN TO "CUSTIN"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS CUST-ID
               FILE STATUS IS WS-CUST-INPUT-STATUS.
           
           SELECT ACCOUNT-INPUT-FILE
               ASSIGN TO "ACCTIN"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS ACCT-NUMBER
               FILE STATUS IS WS-ACCT-INPUT-STATUS.
           
           SELECT CUSTOMER-SUMMARY-REPORT
               ASSIGN TO "CUSTSUMM"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-CUST-SUMM-STATUS.
           
           SELECT ACCOUNT-SUMMARY-REPORT
               ASSIGN TO "ACCTSUMM"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-ACCT-SUMM-STATUS.
           
           SELECT AGING-REPORT-FILE
               ASSIGN TO "AGINGRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-AGING-STATUS.
           
           SELECT STATISTICS-REPORT
               ASSIGN TO "STATRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-STAT-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  CUSTOMER-INPUT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 650 CHARACTERS.
       COPY CUSTOMER-REC.
       
       FD  ACCOUNT-INPUT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       COPY ACCOUNT-REC.
       
       FD  CUSTOMER-SUMMARY-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  CUSTOMER-SUMMARY-LINE           PIC X(132).
       
       FD  ACCOUNT-SUMMARY-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  ACCOUNT-SUMMARY-LINE            PIC X(132).
       
       FD  AGING-REPORT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  AGING-REPORT-LINE               PIC X(132).
       
       FD  STATISTICS-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  STATISTICS-LINE                 PIC X(132).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-CUST-INPUT-STATUS        PIC X(02) VALUE SPACES.
           05  WS-ACCT-INPUT-STATUS        PIC X(02) VALUE SPACES.
           05  WS-CUST-SUMM-STATUS         PIC X(02) VALUE SPACES.
           05  WS-ACCT-SUMM-STATUS         PIC X(02) VALUE SPACES.
           05  WS-AGING-STATUS             PIC X(02) VALUE SPACES.
           05  WS-STAT-STATUS              PIC X(02) VALUE SPACES.
       
       01  WS-CUSTOMER-COUNTERS.
           05  WS-TOTAL-CUSTOMERS          PIC 9(09) COMP VALUE ZERO.
           05  WS-ACTIVE-CUSTOMERS         PIC 9(09) COMP VALUE ZERO.
           05  WS-INACTIVE-CUSTOMERS       PIC 9(07) COMP VALUE ZERO.
           05  WS-SUSPENDED-CUSTOMERS      PIC 9(07) COMP VALUE ZERO.
           05  WS-CLOSED-CUSTOMERS         PIC 9(07) COMP VALUE ZERO.
           05  WS-EXCELLENT-RATING-COUNT   PIC 9(07) COMP VALUE ZERO.
           05  WS-GOOD-RATING-COUNT        PIC 9(07) COMP VALUE ZERO.
           05  WS-FAIR-RATING-COUNT        PIC 9(07) COMP VALUE ZERO.
           05  WS-POOR-RATING-COUNT        PIC 9(07) COMP VALUE ZERO.
       
       01  WS-ACCOUNT-COUNTERS.
           05  WS-TOTAL-ACCOUNTS           PIC 9(09) COMP VALUE ZERO.
           05  WS-CHECKING-COUNT           PIC 9(09) COMP VALUE ZERO.
           05  WS-SAVINGS-COUNT            PIC 9(09) COMP VALUE ZERO.
           05  WS-MONEY-MARKET-COUNT       PIC 9(07) COMP VALUE ZERO.
           05  WS-CD-COUNT                 PIC 9(07) COMP VALUE ZERO.
           05  WS-LOAN-COUNT               PIC 9(07) COMP VALUE ZERO.
           05  WS-CREDIT-CARD-COUNT        PIC 9(07) COMP VALUE ZERO.
           05  WS-OPEN-ACCOUNTS            PIC 9(09) COMP VALUE ZERO.
           05  WS-CLOSED-ACCOUNTS          PIC 9(07) COMP VALUE ZERO.
           05  WS-FROZEN-ACCOUNTS          PIC 9(05) COMP VALUE ZERO.
           05  WS-DORMANT-ACCOUNTS         PIC 9(05) COMP VALUE ZERO.
       
       01  WS-CUSTOMER-TOTALS.
           05  WS-TOTAL-CREDIT-LIMIT       PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-CUST-BALANCE       PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-YTD-PURCHASES      PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-LTD-PURCHASES      PIC S9(17)V99 COMP-3 VALUE ZERO.
           05  WS-AVG-CREDIT-LIMIT         PIC S9(11)V99 COMP-3 VALUE ZERO.
           05  WS-AVG-CUSTOMER-BALANCE     PIC S9(11)V99 COMP-3 VALUE ZERO.
       
       01  WS-ACCOUNT-TOTALS.
           05  WS-TOTAL-DEPOSITS           PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-LOANS              PIC S9(15)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-INTEREST-PAID      PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-FEES-COLLECTED     PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-TOTAL-OVERDRAFTS         PIC S9(11)V99 COMP-3 VALUE ZERO.
           05  WS-AVG-ACCOUNT-BALANCE      PIC S9(11)V99 COMP-3 VALUE ZERO.
       
       01  WS-AGING-BUCKETS.
           05  WS-CURRENT-BUCKET.
               10  WS-CURRENT-COUNT        PIC 9(09) COMP VALUE ZERO.
               10  WS-CURRENT-AMOUNT       PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-BUCKET-30-DAYS.
               10  WS-30DAY-COUNT          PIC 9(07) COMP VALUE ZERO.
               10  WS-30DAY-AMOUNT         PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-BUCKET-60-DAYS.
               10  WS-60DAY-COUNT          PIC 9(07) COMP VALUE ZERO.
               10  WS-60DAY-AMOUNT         PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-BUCKET-90-DAYS.
               10  WS-90DAY-COUNT          PIC 9(07) COMP VALUE ZERO.
               10  WS-90DAY-AMOUNT         PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-BUCKET-OVER-90.
               10  WS-OVER90-COUNT         PIC 9(07) COMP VALUE ZERO.
               10  WS-OVER90-AMOUNT        PIC S9(13)V99 COMP-3 VALUE ZERO.
       
       01  WS-BRANCH-STATISTICS.
           05  WS-BRANCH-TABLE OCCURS 50 TIMES INDEXED BY BRANCH-IDX.
               10  WS-BRANCH-CODE          PIC X(04).
               10  WS-BRANCH-CUST-COUNT    PIC 9(07) COMP.
               10  WS-BRANCH-ACCT-COUNT    PIC 9(07) COMP.
               10  WS-BRANCH-BALANCE       PIC S9(13)V99 COMP-3.
       
       01  WS-DATE-CALCULATIONS.
           05  WS-DAYS-SINCE-UPDATE        PIC 9(05).
           05  WS-ACCOUNT-AGE-DAYS         PIC 9(05).
           05  WS-CUSTOMER-AGE-DAYS        PIC 9(05).
           05  WS-WORK-DATE-1              PIC 9(08).
           05  WS-WORK-DATE-2              PIC 9(08).
       
       01  WS-REPORT-HEADERS.
           05  WS-CUST-SUMM-HEADER1.
               10  FILLER                  PIC X(55) VALUE
                   '*** CUSTOMER SUMMARY REPORT ***'.
               10  FILLER                  PIC X(77) VALUE SPACES.
           05  WS-CUST-SUMM-HEADER2.
               10  FILLER                  PIC X(12) VALUE 'CUSTOMER ID'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(30) VALUE 'CUSTOMER NAME'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(06) VALUE 'STATUS'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(06) VALUE 'RATING'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(15) VALUE 'CREDIT LIMIT'.
               10  FILLER                  PIC X(02) VALUE SPACES.
               10  FILLER                  PIC X(15) VALUE 'BALANCE'.
               10  FILLER                  PIC X(38) VALUE SPACES.
       
       01  WS-CUST-DETAIL-LINE.
           05  CUST-DL-ID                  PIC Z(9)9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  CUST-DL-NAME                PIC X(30).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  CUST-DL-STATUS              PIC X(06).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  CUST-DL-RATING              PIC X(06).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  CUST-DL-CREDIT              PIC $$$,$$9,999.99.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  CUST-DL-BALANCE             PIC $$$,$$9,999.99-.
           05  FILLER                      PIC X(30) VALUE SPACES.
       
       01  WS-ACCT-SUMM-HEADER1.
           05  FILLER                      PIC X(55) VALUE
               '*** ACCOUNT SUMMARY REPORT ***'.
           05  FILLER                      PIC X(77) VALUE SPACES.
       
       01  WS-ACCT-SUMM-HEADER2.
           05  FILLER                      PIC X(14) VALUE 'ACCOUNT NUMBER'.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  FILLER                      PIC X(14) VALUE 'ACCOUNT TYPE'.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  FILLER                      PIC X(17) VALUE 'CURRENT BALANCE'.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  FILLER                      PIC X(10) VALUE 'LAST TRANS'.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  FILLER                      PIC X(06) VALUE 'STATUS'.
           05  FILLER                      PIC X(63) VALUE SPACES.
       
       01  WS-ACCT-DETAIL-LINE.
           05  ACCT-DL-NUMBER              PIC Z(13)9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  ACCT-DL-TYPE                PIC X(14).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  ACCT-DL-BALANCE             PIC $$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  ACCT-DL-LAST-TRAN           PIC 99/99/9999.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  ACCT-DL-STATUS              PIC X(06).
           05  FILLER                      PIC X(55) VALUE SPACES.
       
       01  WS-AGING-HEADER1.
           05  FILLER                      PIC X(55) VALUE
               '*** AGING ANALYSIS REPORT ***'.
           05  FILLER                      PIC X(77) VALUE SPACES.
       
       01  WS-AGING-DETAIL-LINE.
           05  AGING-DL-BUCKET             PIC X(15).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  AGING-DL-COUNT              PIC ZZZ,ZZZ,ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  AGING-DL-AMOUNT             PIC $$$,$$$,$$$,$$9.99-.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  AGING-DL-PERCENT            PIC ZZ9.99.
           05  FILLER                      PIC X(01) VALUE '%'.
           05  FILLER                      PIC X(72) VALUE SPACES.
       
       01  WS-STAT-HEADER1.
           05  FILLER                      PIC X(55) VALUE
               '*** STATISTICAL ANALYSIS REPORT ***'.
           05  FILLER                      PIC X(77) VALUE SPACES.
       
       01  WS-STAT-LINE.
           05  STAT-LABEL                  PIC X(40).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  STAT-COUNT                  PIC ZZZ,ZZZ,ZZ9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  STAT-AMOUNT                 PIC $$$,$$$,$$$,$$9.99-.
           05  FILLER                      PIC X(56) VALUE SPACES.
       
       01  WS-PERCENTAGE-WORK.
           05  WS-PERCENT-CALC             PIC 9(03)V99.
           05  WS-DIVISOR                  PIC 9(13)V99.
           05  WS-DIVIDEND                 PIC 9(13)V99.
       
       01  WS-PAGE-CONTROL.
           05  WS-PAGE-NUMBER              PIC 9(05) VALUE 1.
           05  WS-LINE-COUNT               PIC 9(03) VALUE 99.
           05  WS-LINES-PER-PAGE           PIC 9(03) VALUE 55.
       
       01  WS-PAGE-HEADER.
           05  FILLER                      PIC X(40) VALUE SPACES.
           05  FILLER                      PIC X(06) VALUE 'PAGE: '.
           05  PH-PAGE-NUM                 PIC ZZ,ZZ9.
           05  FILLER                      PIC X(80) VALUE SPACES.
       
       01  WS-DATE-HEADER.
           05  FILLER                      PIC X(13) VALUE 'REPORT DATE: '.
           05  DH-MONTH                    PIC 99.
           05  FILLER                      PIC X VALUE '/'.
           05  DH-DAY                      PIC 99.
           05  FILLER                      PIC X VALUE '/'.
           05  DH-YEAR                     PIC 9999.
           05  FILLER                      PIC X(105) VALUE SPACES.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'RPGEN001'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-GENERATE-CUSTOMER-REPORT
           PERFORM 3000-GENERATE-ACCOUNT-REPORT
           PERFORM 4000-GENERATE-AGING-REPORT
           PERFORM 5000-GENERATE-STATISTICS-REPORT
           PERFORM 6000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-CUSTOMER-COUNTERS
                      WS-ACCOUNT-COUNTERS
                      WS-CUSTOMER-TOTALS
                      WS-ACCOUNT-TOTALS
                      WS-AGING-BUCKETS
                      WS-BRANCH-STATISTICS
           
           MOVE 'RPGEN001' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           PERFORM 1100-OPEN-FILES
           .
       
       1100-OPEN-FILES.
           OPEN INPUT CUSTOMER-INPUT-FILE
           IF WS-CUST-INPUT-STATUS NOT = '00' AND
              WS-CUST-INPUT-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING CUSTOMER INPUT FILE: '
                       WS-CUST-INPUT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN INPUT ACCOUNT-INPUT-FILE
           IF WS-ACCT-INPUT-STATUS NOT = '00' AND
              WS-ACCT-INPUT-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING ACCOUNT INPUT FILE: '
                       WS-ACCT-INPUT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT CUSTOMER-SUMMARY-REPORT
           IF WS-CUST-SUMM-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING CUSTOMER SUMMARY REPORT: '
                       WS-CUST-SUMM-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT ACCOUNT-SUMMARY-REPORT
           IF WS-ACCT-SUMM-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING ACCOUNT SUMMARY REPORT: '
                       WS-ACCT-SUMM-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT AGING-REPORT-FILE
           IF WS-AGING-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING AGING REPORT: '
                       WS-AGING-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT STATISTICS-REPORT
           IF WS-STAT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING STATISTICS REPORT: '
                       WS-STAT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           .
       
      ******************************************************************
      * CUSTOMER REPORT GENERATION                                     *
      ******************************************************************
       2000-GENERATE-CUSTOMER-REPORT.
           PERFORM 2100-WRITE-CUSTOMER-HEADERS
           PERFORM 2200-READ-CUSTOMER-FILE
           PERFORM 2300-PROCESS-CUSTOMER-RECORD
               UNTIL WS-EOF
           PERFORM 2400-WRITE-CUSTOMER-SUMMARY
           .
       
       2100-WRITE-CUSTOMER-HEADERS.
           MOVE 1 TO WS-PAGE-NUMBER
           MOVE ZERO TO WS-LINE-COUNT
           
           MOVE WS-CURR-MONTH TO DH-MONTH
           MOVE WS-CURR-DAY TO DH-DAY
           MOVE WS-CURR-YEAR TO DH-YEAR
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-DATE-HEADER
           
           MOVE WS-PAGE-NUMBER TO PH-PAGE-NUM
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-PAGE-HEADER
           
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-CUST-SUMM-HEADER1
           MOVE SPACES TO CUSTOMER-SUMMARY-LINE
           WRITE CUSTOMER-SUMMARY-LINE
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-CUST-SUMM-HEADER2
           MOVE ALL '-' TO CUSTOMER-SUMMARY-LINE
           WRITE CUSTOMER-SUMMARY-LINE
           
           MOVE 7 TO WS-LINE-COUNT
           .
       
       2200-READ-CUSTOMER-FILE.
           READ CUSTOMER-INPUT-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2300-PROCESS-CUSTOMER-RECORD.
           ADD 1 TO WS-TOTAL-CUSTOMERS
           
           EVALUATE TRUE
               WHEN CUST-ACTIVE
                   ADD 1 TO WS-ACTIVE-CUSTOMERS
               WHEN CUST-INACTIVE
                   ADD 1 TO WS-INACTIVE-CUSTOMERS
               WHEN CUST-SUSPENDED
                   ADD 1 TO WS-SUSPENDED-CUSTOMERS
               WHEN CUST-CLOSED
                   ADD 1 TO WS-CLOSED-CUSTOMERS
           END-EVALUATE
           
           EVALUATE TRUE
               WHEN CUST-EXCELLENT
                   ADD 1 TO WS-EXCELLENT-RATING-COUNT
               WHEN CUST-GOOD
                   ADD 1 TO WS-GOOD-RATING-COUNT
               WHEN CUST-FAIR
                   ADD 1 TO WS-FAIR-RATING-COUNT
               WHEN CUST-POOR
                   ADD 1 TO WS-POOR-RATING-COUNT
           END-EVALUATE
           
           ADD CUST-CREDIT-LIMIT TO WS-TOTAL-CREDIT-LIMIT
           ADD CUST-BALANCE TO WS-TOTAL-CUST-BALANCE
           ADD CUST-YTD-PURCHASES TO WS-TOTAL-YTD-PURCHASES
           ADD CUST-LTD-PURCHASES TO WS-TOTAL-LTD-PURCHASES
           
           PERFORM 2310-UPDATE-BRANCH-STATS
           
           IF WS-LINE-COUNT >= WS-LINES-PER-PAGE
               PERFORM 2320-WRITE-PAGE-BREAK
           END-IF
           
           PERFORM 2330-WRITE-CUSTOMER-DETAIL
           PERFORM 2200-READ-CUSTOMER-FILE
           .
       
       2310-UPDATE-BRANCH-STATS.
           PERFORM VARYING BRANCH-IDX FROM 1 BY 1
               UNTIL BRANCH-IDX > 50
               IF WS-BRANCH-CODE(BRANCH-IDX) = SPACES
                   MOVE CUST-BRANCH-CODE TO 
                       WS-BRANCH-CODE(BRANCH-IDX)
                   ADD 1 TO WS-BRANCH-CUST-COUNT(BRANCH-IDX)
                   ADD CUST-BALANCE TO WS-BRANCH-BALANCE(BRANCH-IDX)
                   EXIT PERFORM
               ELSE IF WS-BRANCH-CODE(BRANCH-IDX) = CUST-BRANCH-CODE
                   ADD 1 TO WS-BRANCH-CUST-COUNT(BRANCH-IDX)
                   ADD CUST-BALANCE TO WS-BRANCH-BALANCE(BRANCH-IDX)
                   EXIT PERFORM
               END-IF
           END-PERFORM
           .
       
       2320-WRITE-PAGE-BREAK.
           MOVE SPACES TO CUSTOMER-SUMMARY-LINE
           WRITE CUSTOMER-SUMMARY-LINE
           ADD 1 TO WS-PAGE-NUMBER
           MOVE ZERO TO WS-LINE-COUNT
           PERFORM 2100-WRITE-CUSTOMER-HEADERS
           .
       
       2330-WRITE-CUSTOMER-DETAIL.
           MOVE CUST-ID TO CUST-DL-ID
           STRING CUST-LAST-NAME ', ' CUST-FIRST-NAME
               DELIMITED BY '  '
               INTO CUST-DL-NAME
           
           EVALUATE TRUE
               WHEN CUST-ACTIVE
                   MOVE 'ACTIVE' TO CUST-DL-STATUS
               WHEN CUST-INACTIVE
                   MOVE 'INACT' TO CUST-DL-STATUS
               WHEN CUST-SUSPENDED
                   MOVE 'SUSP' TO CUST-DL-STATUS
               WHEN CUST-CLOSED
                   MOVE 'CLOSED' TO CUST-DL-STATUS
               WHEN OTHER
                   MOVE 'UNKNWN' TO CUST-DL-STATUS
           END-EVALUATE
           
           EVALUATE TRUE
               WHEN CUST-EXCELLENT
                   MOVE 'A-EXCL' TO CUST-DL-RATING
               WHEN CUST-GOOD
                   MOVE 'B-GOOD' TO CUST-DL-RATING
               WHEN CUST-FAIR
                   MOVE 'C-FAIR' TO CUST-DL-RATING
               WHEN CUST-POOR
                   MOVE 'D-POOR' TO CUST-DL-RATING
               WHEN OTHER
                   MOVE 'UNKNWN' TO CUST-DL-RATING
           END-EVALUATE
           
           MOVE CUST-CREDIT-LIMIT TO CUST-DL-CREDIT
           MOVE CUST-BALANCE TO CUST-DL-BALANCE
           
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-CUST-DETAIL-LINE
           ADD 1 TO WS-LINE-COUNT
           .
       
       2400-WRITE-CUSTOMER-SUMMARY.
           MOVE SPACES TO CUSTOMER-SUMMARY-LINE
           WRITE CUSTOMER-SUMMARY-LINE
           MOVE ALL '=' TO CUSTOMER-SUMMARY-LINE
           WRITE CUSTOMER-SUMMARY-LINE
           MOVE '*** CUSTOMER SUMMARY TOTALS ***' TO 
               CUSTOMER-SUMMARY-LINE
           WRITE CUSTOMER-SUMMARY-LINE
           MOVE SPACES TO CUSTOMER-SUMMARY-LINE
           WRITE CUSTOMER-SUMMARY-LINE
           
           MOVE 'TOTAL CUSTOMERS:' TO STAT-LABEL
           MOVE WS-TOTAL-CUSTOMERS TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'ACTIVE CUSTOMERS:' TO STAT-LABEL
           MOVE WS-ACTIVE-CUSTOMERS TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'TOTAL CREDIT LIMIT:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-TOTAL-CREDIT-LIMIT TO STAT-AMOUNT
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'TOTAL CUSTOMER BALANCE:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-TOTAL-CUST-BALANCE TO STAT-AMOUNT
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-STAT-LINE
           
           IF WS-TOTAL-CUSTOMERS > ZERO
               COMPUTE WS-AVG-CREDIT-LIMIT = 
                   WS-TOTAL-CREDIT-LIMIT / WS-TOTAL-CUSTOMERS
               COMPUTE WS-AVG-CUSTOMER-BALANCE = 
                   WS-TOTAL-CUST-BALANCE / WS-TOTAL-CUSTOMERS
           END-IF
           
           MOVE 'AVERAGE CREDIT LIMIT:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-AVG-CREDIT-LIMIT TO STAT-AMOUNT
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'AVERAGE BALANCE:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-AVG-CUSTOMER-BALANCE TO STAT-AMOUNT
           WRITE CUSTOMER-SUMMARY-LINE FROM WS-STAT-LINE
           .
       
      ******************************************************************
      * ACCOUNT REPORT GENERATION                                      *
      ******************************************************************
       3000-GENERATE-ACCOUNT-REPORT.
           SET WS-NOT-EOF TO TRUE
           PERFORM 3100-WRITE-ACCOUNT-HEADERS
           PERFORM 3200-READ-ACCOUNT-FILE
           PERFORM 3300-PROCESS-ACCOUNT-RECORD
               UNTIL WS-EOF
           PERFORM 3400-WRITE-ACCOUNT-SUMMARY
           .
       
       3100-WRITE-ACCOUNT-HEADERS.
           MOVE 1 TO WS-PAGE-NUMBER
           MOVE ZERO TO WS-LINE-COUNT
           
           MOVE WS-CURR-MONTH TO DH-MONTH
           MOVE WS-CURR-DAY TO DH-DAY
           MOVE WS-CURR-YEAR TO DH-YEAR
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-DATE-HEADER
           
           MOVE WS-PAGE-NUMBER TO PH-PAGE-NUM
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-PAGE-HEADER
           
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-ACCT-SUMM-HEADER1
           MOVE SPACES TO ACCOUNT-SUMMARY-LINE
           WRITE ACCOUNT-SUMMARY-LINE
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-ACCT-SUMM-HEADER2
           MOVE ALL '-' TO ACCOUNT-SUMMARY-LINE
           WRITE ACCOUNT-SUMMARY-LINE
           
           MOVE 7 TO WS-LINE-COUNT
           .
       
       3200-READ-ACCOUNT-FILE.
           READ ACCOUNT-INPUT-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       3300-PROCESS-ACCOUNT-RECORD.
           ADD 1 TO WS-TOTAL-ACCOUNTS
           
           EVALUATE TRUE
               WHEN ACCT-CHECKING
                   ADD 1 TO WS-CHECKING-COUNT
               WHEN ACCT-SAVINGS
                   ADD 1 TO WS-SAVINGS-COUNT
               WHEN ACCT-MONEY-MARKET
                   ADD 1 TO WS-MONEY-MARKET-COUNT
               WHEN ACCT-CD
                   ADD 1 TO WS-CD-COUNT
               WHEN ACCT-LOAN
                   ADD 1 TO WS-LOAN-COUNT
               WHEN ACCT-CREDIT-CARD
                   ADD 1 TO WS-CREDIT-CARD-COUNT
           END-EVALUATE
           
           EVALUATE TRUE
               WHEN ACCT-OPEN
                   ADD 1 TO WS-OPEN-ACCOUNTS
               WHEN ACCT-CLOSED
                   ADD 1 TO WS-CLOSED-ACCOUNTS
               WHEN ACCT-FROZEN
                   ADD 1 TO WS-FROZEN-ACCOUNTS
               WHEN ACCT-DORMANT
                   ADD 1 TO WS-DORMANT-ACCOUNTS
           END-EVALUATE
           
           IF ACCT-CURRENT-BAL > ZERO
               ADD ACCT-CURRENT-BAL TO WS-TOTAL-DEPOSITS
           ELSE
               ADD ACCT-CURRENT-BAL TO WS-TOTAL-LOANS
           END-IF
           
           ADD ACCT-INTEREST-YTD TO WS-TOTAL-INTEREST-PAID
           ADD ACCT-FEES-YTD TO WS-TOTAL-FEES-COLLECTED
           
           IF ACCT-CURRENT-BAL < ZERO
               ADD ACCT-CURRENT-BAL TO WS-TOTAL-OVERDRAFTS
           END-IF
           
           PERFORM 3310-CALCULATE-AGING
           
           IF WS-LINE-COUNT >= WS-LINES-PER-PAGE
               PERFORM 3320-WRITE-ACCT-PAGE-BREAK
           END-IF
           
           PERFORM 3330-WRITE-ACCOUNT-DETAIL
           PERFORM 3200-READ-ACCOUNT-FILE
           .
       
       3310-CALCULATE-AGING.
           COMPUTE WS-WORK-DATE-1 = 
               (ACCT-LAST-TRAN-YR * 10000) +
               (ACCT-LAST-TRAN-MO * 100) +
               ACCT-LAST-TRAN-DY
           
           COMPUTE WS-WORK-DATE-2 = 
               (WS-CURR-YEAR * 10000) +
               (WS-CURR-MONTH * 100) +
               WS-CURR-DAY
           
           COMPUTE WS-DAYS-SINCE-UPDATE = 
               WS-WORK-DATE-2 - WS-WORK-DATE-1
           
           IF WS-DAYS-SINCE-UPDATE <= 30
               ADD 1 TO WS-CURRENT-COUNT
               ADD ACCT-CURRENT-BAL TO WS-CURRENT-AMOUNT
           ELSE IF WS-DAYS-SINCE-UPDATE <= 60
               ADD 1 TO WS-30DAY-COUNT
               ADD ACCT-CURRENT-BAL TO WS-30DAY-AMOUNT
           ELSE IF WS-DAYS-SINCE-UPDATE <= 90
               ADD 1 TO WS-60DAY-COUNT
               ADD ACCT-CURRENT-BAL TO WS-60DAY-AMOUNT
           ELSE IF WS-DAYS-SINCE-UPDATE <= 120
               ADD 1 TO WS-90DAY-COUNT
               ADD ACCT-CURRENT-BAL TO WS-90DAY-AMOUNT
           ELSE
               ADD 1 TO WS-OVER90-COUNT
               ADD ACCT-CURRENT-BAL TO WS-OVER90-AMOUNT
           END-IF
           .
       
       3320-WRITE-ACCT-PAGE-BREAK.
           MOVE SPACES TO ACCOUNT-SUMMARY-LINE
           WRITE ACCOUNT-SUMMARY-LINE
           ADD 1 TO WS-PAGE-NUMBER
           MOVE ZERO TO WS-LINE-COUNT
           PERFORM 3100-WRITE-ACCOUNT-HEADERS
           .
       
       3330-WRITE-ACCOUNT-DETAIL.
           MOVE ACCT-NUMBER TO ACCT-DL-NUMBER
           
           EVALUATE TRUE
               WHEN ACCT-CHECKING
                   MOVE 'CHECKING' TO ACCT-DL-TYPE
               WHEN ACCT-SAVINGS
                   MOVE 'SAVINGS' TO ACCT-DL-TYPE
               WHEN ACCT-MONEY-MARKET
                   MOVE 'MONEY MARKET' TO ACCT-DL-TYPE
               WHEN ACCT-CD
                   MOVE 'CERTIFICATE' TO ACCT-DL-TYPE
               WHEN ACCT-LOAN
                   MOVE 'LOAN' TO ACCT-DL-TYPE
               WHEN ACCT-CREDIT-CARD
                   MOVE 'CREDIT CARD' TO ACCT-DL-TYPE
               WHEN OTHER
                   MOVE 'UNKNOWN' TO ACCT-DL-TYPE
           END-EVALUATE
           
           MOVE ACCT-CURRENT-BAL TO ACCT-DL-BALANCE
           
           MOVE ACCT-LAST-TRAN-MO TO ACCT-DL-LAST-TRAN(1:2)
           MOVE '/' TO ACCT-DL-LAST-TRAN(3:1)
           MOVE ACCT-LAST-TRAN-DY TO ACCT-DL-LAST-TRAN(4:2)
           MOVE '/' TO ACCT-DL-LAST-TRAN(6:1)
           MOVE ACCT-LAST-TRAN-YR TO ACCT-DL-LAST-TRAN(7:4)
           
           EVALUATE TRUE
               WHEN ACCT-OPEN
                   MOVE 'OPEN' TO ACCT-DL-STATUS
               WHEN ACCT-CLOSED
                   MOVE 'CLOSED' TO ACCT-DL-STATUS
               WHEN ACCT-FROZEN
                   MOVE 'FROZEN' TO ACCT-DL-STATUS
               WHEN ACCT-DORMANT
                   MOVE 'DORMANT' TO ACCT-DL-STATUS
               WHEN OTHER
                   MOVE 'UNKNWN' TO ACCT-DL-STATUS
           END-EVALUATE
           
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-ACCT-DETAIL-LINE
           ADD 1 TO WS-LINE-COUNT
           .
       
       3400-WRITE-ACCOUNT-SUMMARY.
           MOVE SPACES TO ACCOUNT-SUMMARY-LINE
           WRITE ACCOUNT-SUMMARY-LINE
           MOVE ALL '=' TO ACCOUNT-SUMMARY-LINE
           WRITE ACCOUNT-SUMMARY-LINE
           MOVE '*** ACCOUNT SUMMARY TOTALS ***' TO 
               ACCOUNT-SUMMARY-LINE
           WRITE ACCOUNT-SUMMARY-LINE
           MOVE SPACES TO ACCOUNT-SUMMARY-LINE
           WRITE ACCOUNT-SUMMARY-LINE
           
           MOVE 'TOTAL ACCOUNTS:' TO STAT-LABEL
           MOVE WS-TOTAL-ACCOUNTS TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'CHECKING ACCOUNTS:' TO STAT-LABEL
           MOVE WS-CHECKING-COUNT TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'SAVINGS ACCOUNTS:' TO STAT-LABEL
           MOVE WS-SAVINGS-COUNT TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'TOTAL DEPOSITS:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-TOTAL-DEPOSITS TO STAT-AMOUNT
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'TOTAL LOANS:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-TOTAL-LOANS TO STAT-AMOUNT
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'TOTAL INTEREST PAID:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-TOTAL-INTEREST-PAID TO STAT-AMOUNT
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-STAT-LINE
           
           MOVE 'TOTAL FEES COLLECTED:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-TOTAL-FEES-COLLECTED TO STAT-AMOUNT
           WRITE ACCOUNT-SUMMARY-LINE FROM WS-STAT-LINE
           .
       
      ******************************************************************
      * AGING REPORT GENERATION                                        *
      ******************************************************************
       4000-GENERATE-AGING-REPORT.
           PERFORM 4100-WRITE-AGING-HEADERS
           PERFORM 4200-WRITE-AGING-DETAILS
           .
       
       4100-WRITE-AGING-HEADERS.
           MOVE WS-CURR-MONTH TO DH-MONTH
           MOVE WS-CURR-DAY TO DH-DAY
           MOVE WS-CURR-YEAR TO DH-YEAR
           WRITE AGING-REPORT-LINE FROM WS-DATE-HEADER
           
           WRITE AGING-REPORT-LINE FROM WS-AGING-HEADER1
           MOVE SPACES TO AGING-REPORT-LINE
           WRITE AGING-REPORT-LINE
           .
       
       4200-WRITE-AGING-DETAILS.
           COMPUTE WS-TOTAL-AMOUNT = 
               WS-CURRENT-AMOUNT + WS-30DAY-AMOUNT +
               WS-60DAY-AMOUNT + WS-90DAY-AMOUNT + WS-OVER90-AMOUNT
           
           MOVE 'CURRENT (0-30)' TO AGING-DL-BUCKET
           MOVE WS-CURRENT-COUNT TO AGING-DL-COUNT
           MOVE WS-CURRENT-AMOUNT TO AGING-DL-AMOUNT
           IF WS-TOTAL-AMOUNT > ZERO
               COMPUTE WS-PERCENT-CALC = 
                   (WS-CURRENT-AMOUNT / WS-TOTAL-AMOUNT) * 100
               MOVE WS-PERCENT-CALC TO AGING-DL-PERCENT
           ELSE
               MOVE ZERO TO AGING-DL-PERCENT
           END-IF
           WRITE AGING-REPORT-LINE FROM WS-AGING-DETAIL-LINE
           
           MOVE '30-60 DAYS' TO AGING-DL-BUCKET
           MOVE WS-30DAY-COUNT TO AGING-DL-COUNT
           MOVE WS-30DAY-AMOUNT TO AGING-DL-AMOUNT
           IF WS-TOTAL-AMOUNT > ZERO
               COMPUTE WS-PERCENT-CALC = 
                   (WS-30DAY-AMOUNT / WS-TOTAL-AMOUNT) * 100
               MOVE WS-PERCENT-CALC TO AGING-DL-PERCENT
           ELSE
               MOVE ZERO TO AGING-DL-PERCENT
           END-IF
           WRITE AGING-REPORT-LINE FROM WS-AGING-DETAIL-LINE
           
           MOVE '60-90 DAYS' TO AGING-DL-BUCKET
           MOVE WS-60DAY-COUNT TO AGING-DL-COUNT
           MOVE WS-60DAY-AMOUNT TO AGING-DL-AMOUNT
           IF WS-TOTAL-AMOUNT > ZERO
               COMPUTE WS-PERCENT-CALC = 
                   (WS-60DAY-AMOUNT / WS-TOTAL-AMOUNT) * 100
               MOVE WS-PERCENT-CALC TO AGING-DL-PERCENT
           ELSE
               MOVE ZERO TO AGING-DL-PERCENT
           END-IF
           WRITE AGING-REPORT-LINE FROM WS-AGING-DETAIL-LINE
           
           MOVE '90-120 DAYS' TO AGING-DL-BUCKET
           MOVE WS-90DAY-COUNT TO AGING-DL-COUNT
           MOVE WS-90DAY-AMOUNT TO AGING-DL-AMOUNT
           IF WS-TOTAL-AMOUNT > ZERO
               COMPUTE WS-PERCENT-CALC = 
                   (WS-90DAY-AMOUNT / WS-TOTAL-AMOUNT) * 100
               MOVE WS-PERCENT-CALC TO AGING-DL-PERCENT
           ELSE
               MOVE ZERO TO AGING-DL-PERCENT
           END-IF
           WRITE AGING-REPORT-LINE FROM WS-AGING-DETAIL-LINE
           
           MOVE 'OVER 120 DAYS' TO AGING-DL-BUCKET
           MOVE WS-OVER90-COUNT TO AGING-DL-COUNT
           MOVE WS-OVER90-AMOUNT TO AGING-DL-AMOUNT
           IF WS-TOTAL-AMOUNT > ZERO
               COMPUTE WS-PERCENT-CALC = 
                   (WS-OVER90-AMOUNT / WS-TOTAL-AMOUNT) * 100
               MOVE WS-PERCENT-CALC TO AGING-DL-PERCENT
           ELSE
               MOVE ZERO TO AGING-DL-PERCENT
           END-IF
           WRITE AGING-REPORT-LINE FROM WS-AGING-DETAIL-LINE
           .
       
      ******************************************************************
      * STATISTICS REPORT GENERATION                                   *
      ******************************************************************
       5000-GENERATE-STATISTICS-REPORT.
           PERFORM 5100-WRITE-STATISTICS-HEADERS
           PERFORM 5200-WRITE-CUSTOMER-STATISTICS
           PERFORM 5300-WRITE-ACCOUNT-STATISTICS
           PERFORM 5400-WRITE-BRANCH-STATISTICS
           .
       
       5100-WRITE-STATISTICS-HEADERS.
           MOVE WS-CURR-MONTH TO DH-MONTH
           MOVE WS-CURR-DAY TO DH-DAY
           MOVE WS-CURR-YEAR TO DH-YEAR
           WRITE STATISTICS-LINE FROM WS-DATE-HEADER
           
           WRITE STATISTICS-LINE FROM WS-STAT-HEADER1
           MOVE SPACES TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           .
       
       5200-WRITE-CUSTOMER-STATISTICS.
           MOVE '=== CUSTOMER STATISTICS ===' TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           MOVE SPACES TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           
           MOVE 'TOTAL CUSTOMERS:' TO STAT-LABEL
           MOVE WS-TOTAL-CUSTOMERS TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE STATISTICS-LINE FROM WS-STAT-LINE
           
           MOVE 'ACTIVE CUSTOMERS:' TO STAT-LABEL
           MOVE WS-ACTIVE-CUSTOMERS TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE STATISTICS-LINE FROM WS-STAT-LINE
           
           MOVE 'EXCELLENT RATING:' TO STAT-LABEL
           MOVE WS-EXCELLENT-RATING-COUNT TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE STATISTICS-LINE FROM WS-STAT-LINE
           
           MOVE 'GOOD RATING:' TO STAT-LABEL
           MOVE WS-GOOD-RATING-COUNT TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE STATISTICS-LINE FROM WS-STAT-LINE
           .
       
       5300-WRITE-ACCOUNT-STATISTICS.
           MOVE SPACES TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           MOVE '=== ACCOUNT STATISTICS ===' TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           MOVE SPACES TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           
           MOVE 'TOTAL ACCOUNTS:' TO STAT-LABEL
           MOVE WS-TOTAL-ACCOUNTS TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE STATISTICS-LINE FROM WS-STAT-LINE
           
           MOVE 'OPEN ACCOUNTS:' TO STAT-LABEL
           MOVE WS-OPEN-ACCOUNTS TO STAT-COUNT
           MOVE ZERO TO STAT-AMOUNT
           WRITE STATISTICS-LINE FROM WS-STAT-LINE
           
           MOVE 'TOTAL DEPOSITS:' TO STAT-LABEL
           MOVE ZERO TO STAT-COUNT
           MOVE WS-TOTAL-DEPOSITS TO STAT-AMOUNT
           WRITE STATISTICS-LINE FROM WS-STAT-LINE
           .
       
       5400-WRITE-BRANCH-STATISTICS.
           MOVE SPACES TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           MOVE '=== BRANCH STATISTICS ===' TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           MOVE SPACES TO STATISTICS-LINE
           WRITE STATISTICS-LINE
           
           PERFORM VARYING BRANCH-IDX FROM 1 BY 1
               UNTIL BRANCH-IDX > 50 OR
                     WS-BRANCH-CODE(BRANCH-IDX) = SPACES
               MOVE WS-BRANCH-CODE(BRANCH-IDX) TO STAT-LABEL
               MOVE WS-BRANCH-CUST-COUNT(BRANCH-IDX) TO STAT-COUNT
               MOVE WS-BRANCH-BALANCE(BRANCH-IDX) TO STAT-AMOUNT
               WRITE STATISTICS-LINE FROM WS-STAT-LINE
           END-PERFORM
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       6000-FINALIZATION.
           PERFORM 6100-CLOSE-FILES
           PERFORM 6200-DISPLAY-COMPLETION
           .
       
       6100-CLOSE-FILES.
           CLOSE CUSTOMER-INPUT-FILE
                 ACCOUNT-INPUT-FILE
                 CUSTOMER-SUMMARY-REPORT
                 ACCOUNT-SUMMARY-REPORT
                 AGING-REPORT-FILE
                 STATISTICS-REPORT
           .
       
       6200-DISPLAY-COMPLETION.
           DISPLAY '*** REPORT GENERATION COMPLETE ***'
           DISPLAY 'TOTAL CUSTOMERS PROCESSED: ' WS-TOTAL-CUSTOMERS
           DISPLAY 'TOTAL ACCOUNTS PROCESSED : ' WS-TOTAL-ACCOUNTS
           MOVE 0 TO RETURN-CODE
           .
