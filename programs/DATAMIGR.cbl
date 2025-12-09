       IDENTIFICATION DIVISION.
       PROGRAM-ID. DATAMIGR.
      ******************************************************************
      * PROGRAM NAME: DATAMIGR                                         *
      * DESCRIPTION:  DATA MIGRATION AND CONVERSION UTILITY            *
      *               MIGRATES DATA BETWEEN SYSTEMS AND FORMATS        *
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
           SELECT LEGACY-CUSTOMER-FILE
               ASSIGN TO "LEGCUST"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-LEGACY-CUST-STATUS.
           
           SELECT NEW-CUSTOMER-FILE
               ASSIGN TO "NEWCUST"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS NEW-CUST-ID
               FILE STATUS IS WS-NEW-CUST-STATUS.
           
           SELECT LEGACY-ACCOUNT-FILE
               ASSIGN TO "LEGACCT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-LEGACY-ACCT-STATUS.
           
           SELECT NEW-ACCOUNT-FILE
               ASSIGN TO "NEWACCT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS NEW-ACCT-NUMBER
               FILE STATUS IS WS-NEW-ACCT-STATUS.
           
           SELECT CONVERSION-LOG
               ASSIGN TO "CONVLOG"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-LOG-STATUS.
           
           SELECT ERROR-REPORT
               ASSIGN TO "CONVERR"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-ERROR-STATUS.
           
           SELECT MAPPING-TABLE
               ASSIGN TO "MAPTABLE"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-MAP-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  LEGACY-CUSTOMER-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       01  LEGACY-CUSTOMER-RECORD.
           05  LEG-CUST-NUMBER             PIC X(08).
           05  LEG-CUST-NAME               PIC X(40).
           05  LEG-CUST-ADDRESS            PIC X(100).
           05  LEG-CUST-PHONE              PIC X(15).
           05  LEG-CUST-SSN                PIC X(11).
           05  LEG-CUST-DOB                PIC X(10).
           05  LEG-CUST-STATUS             PIC X(01).
           05  LEG-CUST-BALANCE            PIC S9(09)V99.
           05  FILLER                      PIC X(300).
       
       FD  NEW-CUSTOMER-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 650 CHARACTERS.
       COPY CUSTOMER-REC.
       
       FD  LEGACY-ACCOUNT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 300 CHARACTERS.
       01  LEGACY-ACCOUNT-RECORD.
           05  LEG-ACCT-NUMBER             PIC X(10).
           05  LEG-ACCT-CUST-NUM           PIC X(08).
           05  LEG-ACCT-TYPE               PIC X(01).
           05  LEG-ACCT-BALANCE            PIC S9(09)V99.
           05  LEG-ACCT-OPEN-DATE          PIC X(08).
           05  LEG-ACCT-RATE               PIC 9(02)V9(04).
           05  LEG-ACCT-STATUS             PIC X(01).
           05  FILLER                      PIC X(240).
       
       FD  NEW-ACCOUNT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       COPY ACCOUNT-REC.
       
       FD  CONVERSION-LOG
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  CONVERSION-LOG-RECORD.
           05  LOG-TIMESTAMP               PIC X(14).
           05  LOG-RECORD-TYPE             PIC X(01).
               88  LOG-CUSTOMER            VALUE 'C'.
               88  LOG-ACCOUNT             VALUE 'A'.
           05  LOG-LEGACY-ID               PIC X(10).
           05  LOG-NEW-ID                  PIC X(12).
           05  LOG-STATUS                  PIC X(02).
               88  LOG-SUCCESS             VALUE 'OK'.
               88  LOG-ERROR               VALUE 'ER'.
               88  LOG-WARNING             VALUE 'WA'.
           05  LOG-MESSAGE                 PIC X(150).
           05  FILLER                      PIC X(10).
       
       FD  ERROR-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  ERROR-REPORT-LINE               PIC X(132).
       
       FD  MAPPING-TABLE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 100 CHARACTERS.
       01  MAPPING-TABLE-RECORD.
           05  MAP-LEGACY-ID               PIC X(10).
           05  MAP-NEW-ID                  PIC X(12).
           05  MAP-RECORD-TYPE             PIC X(01).
           05  MAP-CONVERSION-DATE         PIC 9(08).
           05  FILLER                      PIC X(69).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-LEGACY-CUST-STATUS       PIC X(02) VALUE SPACES.
           05  WS-NEW-CUST-STATUS          PIC X(02) VALUE SPACES.
           05  WS-LEGACY-ACCT-STATUS       PIC X(02) VALUE SPACES.
           05  WS-NEW-ACCT-STATUS          PIC X(02) VALUE SPACES.
           05  WS-LOG-STATUS               PIC X(02) VALUE SPACES.
           05  WS-ERROR-STATUS             PIC X(02) VALUE SPACES.
           05  WS-MAP-STATUS               PIC X(02) VALUE SPACES.
       
       01  WS-MIGRATION-COUNTERS.
           05  WS-CUSTOMERS-READ           PIC 9(09) COMP VALUE ZERO.
           05  WS-CUSTOMERS-CONVERTED      PIC 9(09) COMP VALUE ZERO.
           05  WS-CUSTOMERS-FAILED         PIC 9(07) COMP VALUE ZERO.
           05  WS-ACCOUNTS-READ            PIC 9(09) COMP VALUE ZERO.
           05  WS-ACCOUNTS-CONVERTED       PIC 9(09) COMP VALUE ZERO.
           05  WS-ACCOUNTS-FAILED          PIC 9(07) COMP VALUE ZERO.
           05  WS-TOTAL-ERRORS             PIC 9(07) COMP VALUE ZERO.
           05  WS-TOTAL-WARNINGS           PIC 9(07) COMP VALUE ZERO.
       
       01  WS-ID-GENERATION.
           05  WS-NEXT-CUSTOMER-ID         PIC 9(10) COMP VALUE 1000000001.
           05  WS-NEXT-ACCOUNT-ID          PIC 9(12) COMP VALUE 100000000001.
           05  WS-ID-PREFIX                PIC X(02) VALUE SPACES.
       
       01  WS-CONVERSION-MAPPING-TABLE.
           05  WS-MAP-ENTRY OCCURS 10000 TIMES INDEXED BY MAP-IDX.
               10  WS-MAP-LEGACY-CUST-ID   PIC X(08).
               10  WS-MAP-NEW-CUST-ID      PIC 9(10).
       
       01  WS-MAP-COUNT                    PIC 9(05) COMP VALUE ZERO.
       
       01  WS-DATE-CONVERSION-WORK.
           05  WS-LEGACY-DATE              PIC X(10).
           05  WS-LEGACY-DATE-FORMAT       PIC X(10).
           05  WS-NEW-DATE.
               10  WS-NEW-YEAR             PIC 9(04).
               10  WS-NEW-MONTH            PIC 9(02).
               10  WS-NEW-DAY              PIC 9(02).
       
       01  WS-FIELD-CONVERSION-WORK.
           05  WS-WORK-FIELD               PIC X(100).
           05  WS-WORK-AMOUNT              PIC S9(11)V99 COMP-3.
           05  WS-WORK-RATE                PIC 9(02)V9(06) COMP-3.
       
       01  WS-VALIDATION-FLAGS.
           05  WS-NAME-VALID               PIC X(01).
               88  WS-NAME-OK              VALUE 'Y'.
               88  WS-NAME-BAD             VALUE 'N'.
           05  WS-SSN-VALID                PIC X(01).
               88  WS-SSN-OK               VALUE 'Y'.
               88  WS-SSN-BAD              VALUE 'N'.
           05  WS-DATE-VALID               PIC X(01).
               88  WS-DATE-OK              VALUE 'Y'.
               88  WS-DATE-BAD             VALUE 'N'.
           05  WS-AMOUNT-VALID             PIC X(01).
               88  WS-AMOUNT-OK            VALUE 'Y'.
               88  WS-AMOUNT-BAD           VALUE 'N'.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'DATAMIGR'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-MIGRATE-CUSTOMERS
           PERFORM 3000-MIGRATE-ACCOUNTS
           PERFORM 4000-GENERATE-MAPPING-TABLE
           PERFORM 5000-GENERATE-REPORTS
           PERFORM 6000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-MIGRATION-COUNTERS
                      WS-CONVERSION-MAPPING-TABLE
           
           MOVE 'DATAMIGR' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           PERFORM 1100-OPEN-FILES
           .
       
       1100-OPEN-FILES.
           OPEN INPUT LEGACY-CUSTOMER-FILE
           IF WS-LEGACY-CUST-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING LEGACY CUSTOMER FILE: '
                       WS-LEGACY-CUST-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN INPUT LEGACY-ACCOUNT-FILE
           IF WS-LEGACY-ACCT-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING LEGACY ACCOUNT FILE: '
                       WS-LEGACY-ACCT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT NEW-CUSTOMER-FILE
                       NEW-ACCOUNT-FILE
                       CONVERSION-LOG
                       ERROR-REPORT
                       MAPPING-TABLE
           .
       
      ******************************************************************
      * CUSTOMER MIGRATION SECTION                                     *
      ******************************************************************
       2000-MIGRATE-CUSTOMERS.
           DISPLAY 'MIGRATING CUSTOMERS...'
           
           PERFORM 2100-READ-LEGACY-CUSTOMER
           PERFORM 2200-CONVERT-CUSTOMER
               UNTIL WS-EOF
           
           DISPLAY 'CUSTOMERS MIGRATED: ' WS-CUSTOMERS-CONVERTED
           DISPLAY 'CUSTOMERS FAILED  : ' WS-CUSTOMERS-FAILED
           .
       
       2100-READ-LEGACY-CUSTOMER.
           READ LEGACY-CUSTOMER-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2200-CONVERT-CUSTOMER.
           ADD 1 TO WS-CUSTOMERS-READ
           
           INITIALIZE CUSTOMER-RECORD
           
           PERFORM 2210-GENERATE-NEW-CUSTOMER-ID
           PERFORM 2220-CONVERT-CUSTOMER-FIELDS
           PERFORM 2230-VALIDATE-CONVERTED-CUSTOMER
           
           IF WS-VALID-DATA
               PERFORM 2240-WRITE-NEW-CUSTOMER
               PERFORM 2250-CREATE-ID-MAPPING
               ADD 1 TO WS-CUSTOMERS-CONVERTED
           ELSE
               ADD 1 TO WS-CUSTOMERS-FAILED
               PERFORM 2260-LOG-CONVERSION-ERROR
           END-IF
           
           PERFORM 2100-READ-LEGACY-CUSTOMER
           .
       
       2210-GENERATE-NEW-CUSTOMER-ID.
           MOVE WS-NEXT-CUSTOMER-ID TO CUST-ID
           ADD 1 TO WS-NEXT-CUSTOMER-ID
           .
       
       2220-CONVERT-CUSTOMER-FIELDS.
           PERFORM 2221-CONVERT-NAME-FIELDS
           PERFORM 2222-CONVERT-ADDRESS-FIELDS
           PERFORM 2223-CONVERT-CONTACT-FIELDS
           PERFORM 2224-CONVERT-SSN-FIELD
           PERFORM 2225-CONVERT-BIRTH-DATE
           PERFORM 2226-CONVERT-STATUS
           PERFORM 2227-CONVERT-BALANCE-INFO
           PERFORM 2228-SET-AUDIT-FIELDS
           .
       
       2221-CONVERT-NAME-FIELDS.
           UNSTRING LEG-CUST-NAME DELIMITED BY ', '
               INTO CUST-LAST-NAME CUST-FIRST-NAME
           END-UNSTRING
           .
       
       2222-CONVERT-ADDRESS-FIELDS.
           MOVE LEG-CUST-ADDRESS TO CUST-ADDRESS-LINE1
           MOVE SPACES TO CUST-ADDRESS-LINE2
           MOVE SPACES TO CUST-CITY
           MOVE SPACES TO CUST-STATE
           MOVE SPACES TO CUST-ZIP-CODE
           .
       
       2223-CONVERT-CONTACT-FIELDS.
           MOVE LEG-CUST-PHONE TO CUST-PHONE-HOME
           MOVE SPACES TO CUST-PHONE-WORK
           MOVE SPACES TO CUST-PHONE-MOBILE
           MOVE SPACES TO CUST-EMAIL
           .
       
       2224-CONVERT-SSN-FIELD.
           MOVE FUNCTION NUMVAL(LEG-CUST-SSN) TO CUST-SSN
           .
       
       2225-CONVERT-BIRTH-DATE.
           MOVE LEG-CUST-DOB TO WS-LEGACY-DATE
           PERFORM 2225A-PARSE-LEGACY-DATE
           MOVE WS-NEW-YEAR TO CUST-BIRTH-YEAR
           MOVE WS-NEW-MONTH TO CUST-BIRTH-MONTH
           MOVE WS-NEW-DAY TO CUST-BIRTH-DAY
           .
       
       2225A-PARSE-LEGACY-DATE.
           IF LEG-CUST-DOB(3:1) = '/'
               MOVE LEG-CUST-DOB(1:2) TO WS-NEW-MONTH
               MOVE LEG-CUST-DOB(4:2) TO WS-NEW-DAY
               MOVE LEG-CUST-DOB(7:4) TO WS-NEW-YEAR
           ELSE
               MOVE LEG-CUST-DOB(1:4) TO WS-NEW-YEAR
               MOVE LEG-CUST-DOB(5:2) TO WS-NEW-MONTH
               MOVE LEG-CUST-DOB(7:2) TO WS-NEW-DAY
           END-IF
           .
       
       2226-CONVERT-STATUS.
           EVALUATE LEG-CUST-STATUS
               WHEN 'A'
                   SET CUST-ACTIVE TO TRUE
               WHEN 'I'
                   SET CUST-INACTIVE TO TRUE
               WHEN 'C'
                   SET CUST-CLOSED TO TRUE
               WHEN OTHER
                   SET CUST-ACTIVE TO TRUE
           END-EVALUATE
           .
       
       2227-CONVERT-BALANCE-INFO.
           MOVE LEG-CUST-BALANCE TO CUST-CURRENT-BALANCE
           MOVE ZERO TO CUST-YTD-PURCHASES
           MOVE ZERO TO CUST-YTD-PAYMENTS
           .
       
       2228-SET-AUDIT-FIELDS.
           MOVE WS-CURRENT-DATE-TIME TO CUST-CREATE-DATE
           MOVE WS-CURRENT-TIME TO CUST-CREATE-TIME
           MOVE 'MIGRATION' TO CUST-CREATE-USER
           MOVE WS-CURRENT-DATE-TIME TO CUST-UPDATE-DATE
           MOVE WS-CURRENT-TIME TO CUST-UPDATE-TIME
           MOVE 'MIGRATION' TO CUST-UPDATE-USER
           MOVE 1 TO CUST-UPDATE-COUNT
           .
       
       2230-VALIDATE-CONVERTED-CUSTOMER.
           SET WS-VALID-DATA TO TRUE
           
           IF CUST-LAST-NAME = SPACES
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-TOTAL-ERRORS
           END-IF
           
           IF CUST-SSN = ZERO
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-TOTAL-ERRORS
           END-IF
           .
       
       2240-WRITE-NEW-CUSTOMER.
           WRITE CUSTOMER-RECORD
           IF WS-NEW-CUST-STATUS NOT = '00'
               DISPLAY 'ERROR WRITING CUSTOMER: ' WS-NEW-CUST-STATUS
               ADD 1 TO WS-TOTAL-ERRORS
           END-IF
           .
       
       2250-CREATE-ID-MAPPING.
           ADD 1 TO WS-MAP-COUNT
           IF WS-MAP-COUNT <= 10000
               SET MAP-IDX TO WS-MAP-COUNT
               MOVE LEG-CUST-NUMBER TO WS-MAP-LEGACY-CUST-ID(MAP-IDX)
               MOVE CUST-ID TO WS-MAP-NEW-CUST-ID(MAP-IDX)
           END-IF
           .
       
       2260-LOG-CONVERSION-ERROR.
           INITIALIZE CONVERSION-LOG-RECORD
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           SET LOG-CUSTOMER TO TRUE
           MOVE LEG-CUST-NUMBER TO LOG-LEGACY-ID
           SET LOG-ERROR TO TRUE
           MOVE 'CUSTOMER CONVERSION FAILED' TO LOG-MESSAGE
           WRITE CONVERSION-LOG-RECORD
           .
       
      ******************************************************************
      * ACCOUNT MIGRATION SECTION                                      *
      ******************************************************************
       3000-MIGRATE-ACCOUNTS.
           SET WS-NOT-EOF TO TRUE
           DISPLAY 'MIGRATING ACCOUNTS...'
           
           PERFORM 3100-READ-LEGACY-ACCOUNT
           PERFORM 3200-CONVERT-ACCOUNT
               UNTIL WS-EOF
           
           DISPLAY 'ACCOUNTS MIGRATED: ' WS-ACCOUNTS-CONVERTED
           DISPLAY 'ACCOUNTS FAILED  : ' WS-ACCOUNTS-FAILED
           .
       
       3100-READ-LEGACY-ACCOUNT.
           READ LEGACY-ACCOUNT-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       3200-CONVERT-ACCOUNT.
           ADD 1 TO WS-ACCOUNTS-READ
           
           INITIALIZE ACCOUNT-RECORD
           
           PERFORM 3210-GENERATE-NEW-ACCOUNT-ID
           PERFORM 3220-LOOKUP-CUSTOMER-ID
           PERFORM 3230-CONVERT-ACCOUNT-FIELDS
           PERFORM 3240-VALIDATE-CONVERTED-ACCOUNT
           
           IF WS-VALID-DATA
               PERFORM 3250-WRITE-NEW-ACCOUNT
               ADD 1 TO WS-ACCOUNTS-CONVERTED
           ELSE
               ADD 1 TO WS-ACCOUNTS-FAILED
               PERFORM 3260-LOG-ACCOUNT-ERROR
           END-IF
           
           PERFORM 3100-READ-LEGACY-ACCOUNT
           .
       
       3210-GENERATE-NEW-ACCOUNT-ID.
           MOVE WS-NEXT-ACCOUNT-ID TO ACCT-NUMBER
           ADD 1 TO WS-NEXT-ACCOUNT-ID
           .
       
       3220-LOOKUP-CUSTOMER-ID.
           SET WS-VALID-DATA TO FALSE
           
           PERFORM VARYING MAP-IDX FROM 1 BY 1
               UNTIL MAP-IDX > WS-MAP-COUNT
               IF WS-MAP-LEGACY-CUST-ID(MAP-IDX) = LEG-ACCT-CUST-NUM
                   MOVE WS-MAP-NEW-CUST-ID(MAP-IDX) TO ACCT-CUST-ID
                   SET WS-VALID-DATA TO TRUE
                   EXIT PERFORM
               END-IF
           END-PERFORM
           .
       
       3230-CONVERT-ACCOUNT-FIELDS.
           PERFORM 3231-CONVERT-ACCOUNT-TYPE
           PERFORM 3232-CONVERT-BALANCE-FIELDS
           PERFORM 3233-CONVERT-RATE-FIELDS
           PERFORM 3234-CONVERT-DATE-FIELDS
           PERFORM 3235-SET-ACCOUNT-AUDIT
           .
       
       3231-CONVERT-ACCOUNT-TYPE.
           EVALUATE LEG-ACCT-TYPE
               WHEN 'C'
                   MOVE 'CH' TO ACCT-TYPE
               WHEN 'S'
                   MOVE 'SV' TO ACCT-TYPE
               WHEN 'L'
                   MOVE 'LN' TO ACCT-TYPE
               WHEN OTHER
                   MOVE 'CH' TO ACCT-TYPE
           END-EVALUATE
           .
       
       3232-CONVERT-BALANCE-FIELDS.
           MOVE LEG-ACCT-BALANCE TO ACCT-CURRENT-BAL
           MOVE LEG-ACCT-BALANCE TO ACCT-AVAILABLE-BAL
           MOVE ZERO TO ACCT-PENDING-BAL
           .
       
       3233-CONVERT-RATE-FIELDS.
           MOVE LEG-ACCT-RATE TO ACCT-INTEREST-RATE
           MOVE ZERO TO ACCT-PENALTY-RATE
           .
       
       3234-CONVERT-DATE-FIELDS.
           MOVE LEG-ACCT-OPEN-DATE(1:4) TO ACCT-OPEN-YEAR
           MOVE LEG-ACCT-OPEN-DATE(5:2) TO ACCT-OPEN-MONTH
           MOVE LEG-ACCT-OPEN-DATE(7:2) TO ACCT-OPEN-DAY
           .
       
       3235-SET-ACCOUNT-AUDIT.
           MOVE WS-CURRENT-DATE-TIME TO ACCT-CREATE-DATE
           MOVE WS-CURRENT-TIME TO ACCT-CREATE-TIME
           MOVE 'MIGRATION' TO ACCT-CREATE-USER
           MOVE 1 TO ACCT-UPDATE-COUNT
           .
       
       3240-VALIDATE-CONVERTED-ACCOUNT.
           IF ACCT-CUST-ID = ZERO
               SET WS-INVALID-DATA TO TRUE
           END-IF
           .
       
       3250-WRITE-NEW-ACCOUNT.
           WRITE ACCOUNT-RECORD
           IF WS-NEW-ACCT-STATUS NOT = '00'
               DISPLAY 'ERROR WRITING ACCOUNT: ' WS-NEW-ACCT-STATUS
               ADD 1 TO WS-TOTAL-ERRORS
           END-IF
           .
       
       3260-LOG-ACCOUNT-ERROR.
           INITIALIZE CONVERSION-LOG-RECORD
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           SET LOG-ACCOUNT TO TRUE
           MOVE LEG-ACCT-NUMBER TO LOG-LEGACY-ID
           SET LOG-ERROR TO TRUE
           MOVE 'ACCOUNT CONVERSION FAILED' TO LOG-MESSAGE
           WRITE CONVERSION-LOG-RECORD
           .
       
      ******************************************************************
      * MAPPING TABLE GENERATION                                       *
      ******************************************************************
       4000-GENERATE-MAPPING-TABLE.
           DISPLAY 'GENERATING ID MAPPING TABLE...'
           
           PERFORM VARYING MAP-IDX FROM 1 BY 1
               UNTIL MAP-IDX > WS-MAP-COUNT
               INITIALIZE MAPPING-TABLE-RECORD
               MOVE WS-MAP-LEGACY-CUST-ID(MAP-IDX) TO MAP-LEGACY-ID
               MOVE WS-MAP-NEW-CUST-ID(MAP-IDX) TO MAP-NEW-ID
               MOVE 'C' TO MAP-RECORD-TYPE
               MOVE WS-CURRENT-DATE-TIME TO MAP-CONVERSION-DATE
               WRITE MAPPING-TABLE-RECORD
           END-PERFORM
           
           DISPLAY 'MAPPING ENTRIES CREATED: ' WS-MAP-COUNT
           .
       
      ******************************************************************
      * REPORT GENERATION                                              *
      ******************************************************************
       5000-GENERATE-REPORTS.
           DISPLAY 'GENERATING MIGRATION REPORTS...'
           
           PERFORM 5100-WRITE-SUMMARY-REPORT
           
           DISPLAY 'REPORTS GENERATED'
           .
       
       5100-WRITE-SUMMARY-REPORT.
           MOVE '*** DATA MIGRATION SUMMARY ***' TO ERROR-REPORT-LINE
           WRITE ERROR-REPORT-LINE
           MOVE SPACES TO ERROR-REPORT-LINE
           WRITE ERROR-REPORT-LINE
           
           STRING 'CUSTOMERS READ      : ' WS-CUSTOMERS-READ
               DELIMITED BY SIZE
               INTO ERROR-REPORT-LINE
           WRITE ERROR-REPORT-LINE
           
           STRING 'CUSTOMERS CONVERTED : ' WS-CUSTOMERS-CONVERTED
               DELIMITED BY SIZE
               INTO ERROR-REPORT-LINE
           WRITE ERROR-REPORT-LINE
           
           STRING 'CUSTOMERS FAILED    : ' WS-CUSTOMERS-FAILED
               DELIMITED BY SIZE
               INTO ERROR-REPORT-LINE
           WRITE ERROR-REPORT-LINE
           
           STRING 'ACCOUNTS READ       : ' WS-ACCOUNTS-READ
               DELIMITED BY SIZE
               INTO ERROR-REPORT-LINE
           WRITE ERROR-REPORT-LINE
           
           STRING 'ACCOUNTS CONVERTED  : ' WS-ACCOUNTS-CONVERTED
               DELIMITED BY SIZE
               INTO ERROR-REPORT-LINE
           WRITE ERROR-REPORT-LINE
           
           STRING 'ACCOUNTS FAILED     : ' WS-ACCOUNTS-FAILED
               DELIMITED BY SIZE
               INTO ERROR-REPORT-LINE
           WRITE ERROR-REPORT-LINE
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       6000-FINALIZATION.
           PERFORM 6100-CLOSE-FILES
           PERFORM 6200-DISPLAY-SUMMARY
           .
       
       6100-CLOSE-FILES.
           CLOSE LEGACY-CUSTOMER-FILE
                 LEGACY-ACCOUNT-FILE
                 NEW-CUSTOMER-FILE
                 NEW-ACCOUNT-FILE
                 CONVERSION-LOG
                 ERROR-REPORT
                 MAPPING-TABLE
           .
       
       6200-DISPLAY-SUMMARY.
           DISPLAY '*** DATA MIGRATION COMPLETE ***'
           DISPLAY 'CUSTOMERS CONVERTED: ' WS-CUSTOMERS-CONVERTED
           DISPLAY 'ACCOUNTS CONVERTED : ' WS-ACCOUNTS-CONVERTED
           DISPLAY 'TOTAL ERRORS       : ' WS-TOTAL-ERRORS
           
           IF WS-TOTAL-ERRORS > ZERO
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
