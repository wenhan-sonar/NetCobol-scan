       IDENTIFICATION DIVISION.
       PROGRAM-ID. DATAVAL.
      ******************************************************************
      * PROGRAM NAME: DATAVAL                                          *
      * DESCRIPTION:  DATA VALIDATION AND QUALITY ASSURANCE SYSTEM     *
      *               VALIDATES CUSTOMER AND ACCOUNT DATA              *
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
           SELECT CUSTOMER-INPUT
               ASSIGN TO "CUSTIN"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS CUST-ID
               FILE STATUS IS WS-CUST-INPUT-STATUS.
           
           SELECT ACCOUNT-INPUT
               ASSIGN TO "ACCTIN"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS ACCT-NUMBER
               FILE STATUS IS WS-ACCT-INPUT-STATUS.
           
           SELECT VALIDATION-REPORT
               ASSIGN TO "VALRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-REPORT-STATUS.
           
           SELECT ERROR-DETAIL-FILE
               ASSIGN TO "ERRDET"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-ERROR-STATUS.
           
           SELECT DATA-QUALITY-METRICS
               ASSIGN TO "QUAL MTR"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-METRICS-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  CUSTOMER-INPUT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 650 CHARACTERS.
       COPY CUSTOMER-REC.
       
       FD  ACCOUNT-INPUT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 500 CHARACTERS.
       COPY ACCOUNT-REC.
       
       FD  VALIDATION-REPORT
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  VALIDATION-REPORT-LINE          PIC X(132).
       
       FD  ERROR-DETAIL-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  ERROR-DETAIL-RECORD.
           05  ERR-RECORD-TYPE             PIC X(01).
               88  ERR-CUSTOMER            VALUE 'C'.
               88  ERR-ACCOUNT             VALUE 'A'.
           05  ERR-RECORD-KEY              PIC X(20).
           05  ERR-FIELD-NAME              PIC X(30).
           05  ERR-ERROR-CODE              PIC X(04).
           05  ERR-ERROR-SEVERITY          PIC X(01).
               88  ERR-CRITICAL            VALUE 'C'.
               88  ERR-MAJOR               VALUE 'M'.
               88  ERR-MINOR               VALUE 'N'.
               88  ERR-WARNING             VALUE 'W'.
           05  ERR-ERROR-DESCRIPTION       PIC X(80).
           05  ERR-CURRENT-VALUE           PIC X(50).
           05  FILLER                      PIC X(15).
       
       FD  DATA-QUALITY-METRICS
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 150 CHARACTERS.
       01  QUALITY-METRICS-RECORD.
           05  QM-METRIC-NAME              PIC X(40).
           05  QM-TOTAL-RECORDS            PIC 9(10).
           05  QM-VALID-RECORDS            PIC 9(10).
           05  QM-INVALID-RECORDS          PIC 9(10).
           05  QM-QUALITY-SCORE            PIC 9(03)V99.
           05  FILLER                      PIC X(70).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-CUST-INPUT-STATUS        PIC X(02) VALUE SPACES.
           05  WS-ACCT-INPUT-STATUS        PIC X(02) VALUE SPACES.
           05  WS-REPORT-STATUS            PIC X(02) VALUE SPACES.
           05  WS-ERROR-STATUS             PIC X(02) VALUE SPACES.
           05  WS-METRICS-STATUS           PIC X(02) VALUE SPACES.
       
       01  WS-VALIDATION-COUNTERS.
           05  WS-CUST-RECORDS-READ        PIC 9(10) COMP VALUE ZERO.
           05  WS-CUST-RECORDS-VALID       PIC 9(10) COMP VALUE ZERO.
           05  WS-CUST-RECORDS-INVALID     PIC 9(10) COMP VALUE ZERO.
           05  WS-ACCT-RECORDS-READ        PIC 9(10) COMP VALUE ZERO.
           05  WS-ACCT-RECORDS-VALID       PIC 9(10) COMP VALUE ZERO.
           05  WS-ACCT-RECORDS-INVALID     PIC 9(10) COMP VALUE ZERO.
       
       01  WS-ERROR-SEVERITY-COUNTS.
           05  WS-CRITICAL-ERRORS          PIC 9(07) COMP VALUE ZERO.
           05  WS-MAJOR-ERRORS             PIC 9(07) COMP VALUE ZERO.
           05  WS-MINOR-ERRORS             PIC 9(07) COMP VALUE ZERO.
           05  WS-WARNINGS                 PIC 9(07) COMP VALUE ZERO.
       
       01  WS-FIELD-ERROR-COUNTS.
           05  WS-NAME-ERRORS              PIC 9(07) COMP VALUE ZERO.
           05  WS-ADDRESS-ERRORS           PIC 9(07) COMP VALUE ZERO.
           05  WS-PHONE-ERRORS             PIC 9(07) COMP VALUE ZERO.
           05  WS-EMAIL-ERRORS             PIC 9(07) COMP VALUE ZERO.
           05  WS-SSN-ERRORS               PIC 9(07) COMP VALUE ZERO.
           05  WS-DATE-ERRORS              PIC 9(07) COMP VALUE ZERO.
           05  WS-NUMERIC-ERRORS           PIC 9(07) COMP VALUE ZERO.
           05  WS-BALANCE-ERRORS           PIC 9(07) COMP VALUE ZERO.
       
       01  WS-QUALITY-SCORES.
           05  WS-OVERALL-QUALITY-SCORE    PIC 9(03)V99 VALUE ZERO.
           05  WS-CUSTOMER-QUALITY-SCORE   PIC 9(03)V99 VALUE ZERO.
           05  WS-ACCOUNT-QUALITY-SCORE    PIC 9(03)V99 VALUE ZERO.
       
       01  WS-VALIDATION-WORK.
           05  WS-FIELD-LENGTH             PIC 9(04).
           05  WS-ALPHA-COUNT              PIC 9(04).
           05  WS-NUMERIC-COUNT            PIC 9(04).
           05  WS-SPECIAL-CHAR-COUNT       PIC 9(04).
           05  WS-SPACE-COUNT              PIC 9(04).
       
       01  WS-DATE-VALIDATION.
           05  WS-DATE-WORK                PIC 9(08).
           05  WS-YEAR-PART                PIC 9(04).
           05  WS-MONTH-PART               PIC 9(02).
           05  WS-DAY-PART                 PIC 9(02).
           05  WS-DATE-VALID-FLAG          PIC X(01).
               88  WS-DATE-IS-VALID        VALUE 'Y'.
               88  WS-DATE-IS-INVALID      VALUE 'N'.
       
       01  WS-PHONE-VALIDATION.
           05  WS-PHONE-WORK               PIC X(15).
           05  WS-PHONE-DIGIT-COUNT        PIC 9(02).
           05  WS-PHONE-VALID-FLAG         PIC X(01).
               88  WS-PHONE-IS-VALID       VALUE 'Y'.
               88  WS-PHONE-IS-INVALID     VALUE 'N'.
       
       01  WS-EMAIL-VALIDATION.
           05  WS-EMAIL-WORK               PIC X(60).
           05  WS-AT-SIGN-POS              PIC 9(03).
           05  WS-DOT-AFTER-AT             PIC X(01).
               88  WS-HAS-DOT-AFTER-AT     VALUE 'Y'.
           05  WS-EMAIL-VALID-FLAG         PIC X(01).
               88  WS-EMAIL-IS-VALID       VALUE 'Y'.
               88  WS-EMAIL-IS-INVALID     VALUE 'N'.
       
       01  WS-SSN-VALIDATION.
           05  WS-SSN-WORK                 PIC 9(09).
           05  WS-SSN-VALID-FLAG           PIC X(01).
               88  WS-SSN-IS-VALID         VALUE 'Y'.
               88  WS-SSN-IS-INVALID       VALUE 'N'.
       
       01  WS-NAME-VALIDATION.
           05  WS-NAME-WORK                PIC X(30).
           05  WS-NAME-HAS-ALPHA           PIC X(01).
               88  WS-NAME-CONTAINS-ALPHA  VALUE 'Y'.
           05  WS-NAME-VALID-FLAG          PIC X(01).
               88  WS-NAME-IS-VALID        VALUE 'Y'.
               88  WS-NAME-IS-INVALID      VALUE 'N'.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'DATAVAL'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
           05  WS-MIN-QUALITY-THRESHOLD    PIC 9(03)V99 VALUE 95.00.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-VALIDATE-CUSTOMER-DATA
           PERFORM 3000-VALIDATE-ACCOUNT-DATA
           PERFORM 4000-CALCULATE-QUALITY-METRICS
           PERFORM 5000-GENERATE-REPORTS
           PERFORM 6000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-VALIDATION-COUNTERS
                      WS-ERROR-SEVERITY-COUNTS
                      WS-FIELD-ERROR-COUNTS
                      WS-QUALITY-SCORES
           
           MOVE 'DATAVAL' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           PERFORM 1100-OPEN-FILES
           .
       
       1100-OPEN-FILES.
           OPEN INPUT CUSTOMER-INPUT
           IF WS-CUST-INPUT-STATUS NOT = '00' AND
              WS-CUST-INPUT-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING CUSTOMER INPUT: '
                       WS-CUST-INPUT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN INPUT ACCOUNT-INPUT
           IF WS-ACCT-INPUT-STATUS NOT = '00' AND
              WS-ACCT-INPUT-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING ACCOUNT INPUT: '
                       WS-ACCT-INPUT-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN OUTPUT VALIDATION-REPORT
                       ERROR-DETAIL-FILE
                       DATA-QUALITY-METRICS
           .
       
      ******************************************************************
      * CUSTOMER DATA VALIDATION                                       *
      ******************************************************************
       2000-VALIDATE-CUSTOMER-DATA.
           IF WS-CUST-INPUT-STATUS = '35'
               DISPLAY 'NO CUSTOMER RECORDS TO VALIDATE'
               GO TO 2000-EXIT
           END-IF
           
           DISPLAY 'VALIDATING CUSTOMER DATA...'
           
           PERFORM 2100-READ-CUSTOMER
           PERFORM 2200-VALIDATE-CUSTOMER-RECORD
               UNTIL WS-EOF
           
           DISPLAY 'CUSTOMER VALIDATION COMPLETE'
           DISPLAY 'RECORDS VALIDATED: ' WS-CUST-RECORDS-READ
           DISPLAY 'VALID RECORDS    : ' WS-CUST-RECORDS-VALID
           DISPLAY 'INVALID RECORDS  : ' WS-CUST-RECORDS-INVALID
           .
       2000-EXIT.
           EXIT.
       
       2100-READ-CUSTOMER.
           READ CUSTOMER-INPUT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2200-VALIDATE-CUSTOMER-RECORD.
           ADD 1 TO WS-CUST-RECORDS-READ
           SET WS-VALID-DATA TO TRUE
           
           PERFORM 2210-VALIDATE-CUSTOMER-NAME
           PERFORM 2220-VALIDATE-CUSTOMER-SSN
           PERFORM 2230-VALIDATE-CUSTOMER-BIRTH-DATE
           PERFORM 2240-VALIDATE-CUSTOMER-ADDRESS
           PERFORM 2250-VALIDATE-CUSTOMER-PHONE
           PERFORM 2260-VALIDATE-CUSTOMER-EMAIL
           PERFORM 2270-VALIDATE-CUSTOMER-CREDIT-INFO
           
           IF WS-VALID-DATA
               ADD 1 TO WS-CUST-RECORDS-VALID
           ELSE
               ADD 1 TO WS-CUST-RECORDS-INVALID
           END-IF
           
           PERFORM 2100-READ-CUSTOMER
           .
       
       2210-VALIDATE-CUSTOMER-NAME.
           IF CUST-LAST-NAME = SPACES
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'LAST-NAME' TO ERR-FIELD-NAME
               MOVE '1001' TO ERR-ERROR-CODE
               SET ERR-CRITICAL TO TRUE
               MOVE 'LAST NAME IS REQUIRED' TO ERR-ERROR-DESCRIPTION
               MOVE CUST-LAST-NAME TO ERR-CURRENT-VALUE
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-CRITICAL-ERRORS
               ADD 1 TO WS-NAME-ERRORS
           END-IF
           
           IF CUST-FIRST-NAME = SPACES
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'FIRST-NAME' TO ERR-FIELD-NAME
               MOVE '1002' TO ERR-ERROR-CODE
               SET ERR-CRITICAL TO TRUE
               MOVE 'FIRST NAME IS REQUIRED' TO ERR-ERROR-DESCRIPTION
               MOVE CUST-FIRST-NAME TO ERR-CURRENT-VALUE
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-CRITICAL-ERRORS
               ADD 1 TO WS-NAME-ERRORS
           END-IF
           
           MOVE CUST-LAST-NAME TO WS-NAME-WORK
           PERFORM 2211-CHECK-NAME-VALIDITY
           IF WS-NAME-IS-INVALID
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'LAST-NAME' TO ERR-FIELD-NAME
               MOVE '1003' TO ERR-ERROR-CODE
               SET ERR-MAJOR TO TRUE
               MOVE 'LAST NAME CONTAINS INVALID CHARACTERS' 
                   TO ERR-ERROR-DESCRIPTION
               MOVE CUST-LAST-NAME TO ERR-CURRENT-VALUE
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MAJOR-ERRORS
               ADD 1 TO WS-NAME-ERRORS
           END-IF
           .
       
       2211-CHECK-NAME-VALIDITY.
           SET WS-NAME-IS-VALID TO TRUE
           SET WS-NAME-CONTAINS-ALPHA TO FALSE
           
           INSPECT WS-NAME-WORK TALLYING WS-ALPHA-COUNT 
               FOR ALL 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
           
           IF WS-ALPHA-COUNT = ZERO
               SET WS-NAME-IS-INVALID TO TRUE
           END-IF
           .
       
       2220-VALIDATE-CUSTOMER-SSN.
           IF CUST-SSN = ZERO OR CUST-SSN = 999999999
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'SSN' TO ERR-FIELD-NAME
               MOVE '1004' TO ERR-ERROR-CODE
               SET ERR-CRITICAL TO TRUE
               MOVE 'INVALID SOCIAL SECURITY NUMBER' 
                   TO ERR-ERROR-DESCRIPTION
               MOVE CUST-SSN TO ERR-CURRENT-VALUE
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-CRITICAL-ERRORS
               ADD 1 TO WS-SSN-ERRORS
           END-IF
           .
       
       2230-VALIDATE-CUSTOMER-BIRTH-DATE.
           MOVE CUST-BIRTH-YEAR TO WS-YEAR-PART
           MOVE CUST-BIRTH-MONTH TO WS-MONTH-PART
           MOVE CUST-BIRTH-DAY TO WS-DAY-PART
           
           PERFORM 2231-CHECK-DATE-VALIDITY
           
           IF WS-DATE-IS-INVALID
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'BIRTH-DATE' TO ERR-FIELD-NAME
               MOVE '1005' TO ERR-ERROR-CODE
               SET ERR-MAJOR TO TRUE
               MOVE 'INVALID BIRTH DATE' TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MAJOR-ERRORS
               ADD 1 TO WS-DATE-ERRORS
           END-IF
           .
       
       2231-CHECK-DATE-VALIDITY.
           SET WS-DATE-IS-VALID TO TRUE
           
           IF WS-YEAR-PART < 1900 OR WS-YEAR-PART > WS-CURR-YEAR
               SET WS-DATE-IS-INVALID TO TRUE
           END-IF
           
           IF WS-MONTH-PART < 1 OR WS-MONTH-PART > 12
               SET WS-DATE-IS-INVALID TO TRUE
           END-IF
           
           IF WS-DAY-PART < 1 OR WS-DAY-PART > 31
               SET WS-DATE-IS-INVALID TO TRUE
           END-IF
           .
       
       2240-VALIDATE-CUSTOMER-ADDRESS.
           IF CUST-ADDRESS-LINE1 = SPACES
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'ADDRESS' TO ERR-FIELD-NAME
               MOVE '1006' TO ERR-ERROR-CODE
               SET ERR-MAJOR TO TRUE
               MOVE 'ADDRESS LINE 1 IS REQUIRED' 
                   TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MAJOR-ERRORS
               ADD 1 TO WS-ADDRESS-ERRORS
           END-IF
           
           IF CUST-CITY = SPACES
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'CITY' TO ERR-FIELD-NAME
               MOVE '1007' TO ERR-ERROR-CODE
               SET ERR-MAJOR TO TRUE
               MOVE 'CITY IS REQUIRED' TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MAJOR-ERRORS
               ADD 1 TO WS-ADDRESS-ERRORS
           END-IF
           
           IF CUST-STATE = SPACES
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'STATE' TO ERR-FIELD-NAME
               MOVE '1008' TO ERR-ERROR-CODE
               SET ERR-MAJOR TO TRUE
               MOVE 'STATE IS REQUIRED' TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MAJOR-ERRORS
               ADD 1 TO WS-ADDRESS-ERRORS
           END-IF
           
           IF CUST-ZIP-CODE = SPACES
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'ZIP-CODE' TO ERR-FIELD-NAME
               MOVE '1009' TO ERR-ERROR-CODE
               SET ERR-MINOR TO TRUE
               MOVE 'ZIP CODE IS REQUIRED' TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MINOR-ERRORS
               ADD 1 TO WS-ADDRESS-ERRORS
           END-IF
           .
       
       2250-VALIDATE-CUSTOMER-PHONE.
           IF CUST-PHONE-HOME NOT = SPACES
               MOVE CUST-PHONE-HOME TO WS-PHONE-WORK
               PERFORM 2251-CHECK-PHONE-VALIDITY
               IF WS-PHONE-IS-INVALID
                   MOVE 'C' TO ERR-RECORD-TYPE
                   MOVE CUST-ID TO ERR-RECORD-KEY
                   MOVE 'HOME-PHONE' TO ERR-FIELD-NAME
                   MOVE '1010' TO ERR-ERROR-CODE
                   SET ERR-MINOR TO TRUE
                   MOVE 'INVALID HOME PHONE NUMBER' 
                       TO ERR-ERROR-DESCRIPTION
                   MOVE CUST-PHONE-HOME TO ERR-CURRENT-VALUE
                   PERFORM 2900-WRITE-ERROR-DETAIL
                   ADD 1 TO WS-MINOR-ERRORS
                   ADD 1 TO WS-PHONE-ERRORS
               END-IF
           END-IF
           .
       
       2251-CHECK-PHONE-VALIDITY.
           SET WS-PHONE-IS-VALID TO TRUE
           MOVE ZERO TO WS-PHONE-DIGIT-COUNT
           
           INSPECT WS-PHONE-WORK TALLYING WS-PHONE-DIGIT-COUNT
               FOR ALL '0123456789'
           
           IF WS-PHONE-DIGIT-COUNT < 10
               SET WS-PHONE-IS-INVALID TO TRUE
           END-IF
           .
       
       2260-VALIDATE-CUSTOMER-EMAIL.
           IF CUST-EMAIL NOT = SPACES
               MOVE CUST-EMAIL TO WS-EMAIL-WORK
               PERFORM 2261-CHECK-EMAIL-VALIDITY
               IF WS-EMAIL-IS-INVALID
                   MOVE 'C' TO ERR-RECORD-TYPE
                   MOVE CUST-ID TO ERR-RECORD-KEY
                   MOVE 'EMAIL' TO ERR-FIELD-NAME
                   MOVE '1011' TO ERR-ERROR-CODE
                   SET ERR-MINOR TO TRUE
                   MOVE 'INVALID EMAIL ADDRESS' 
                       TO ERR-ERROR-DESCRIPTION
                   MOVE CUST-EMAIL TO ERR-CURRENT-VALUE
                   PERFORM 2900-WRITE-ERROR-DETAIL
                   ADD 1 TO WS-MINOR-ERRORS
                   ADD 1 TO WS-EMAIL-ERRORS
               END-IF
           END-IF
           .
       
       2261-CHECK-EMAIL-VALIDITY.
           SET WS-EMAIL-IS-VALID TO TRUE
           
           IF WS-EMAIL-WORK NOT CONTAINS '@'
               SET WS-EMAIL-IS-INVALID TO TRUE
           END-IF
           
           IF WS-EMAIL-WORK NOT CONTAINS '.'
               SET WS-EMAIL-IS-INVALID TO TRUE
           END-IF
           .
       
       2270-VALIDATE-CUSTOMER-CREDIT-INFO.
           IF CUST-CREDIT-LIMIT < ZERO
               MOVE 'C' TO ERR-RECORD-TYPE
               MOVE CUST-ID TO ERR-RECORD-KEY
               MOVE 'CREDIT-LIMIT' TO ERR-FIELD-NAME
               MOVE '1012' TO ERR-ERROR-CODE
               SET ERR-MAJOR TO TRUE
               MOVE 'CREDIT LIMIT CANNOT BE NEGATIVE' 
                   TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MAJOR-ERRORS
               ADD 1 TO WS-NUMERIC-ERRORS
           END-IF
           .
       
       2900-WRITE-ERROR-DETAIL.
           WRITE ERROR-DETAIL-RECORD
           ADD 1 TO WS-ERROR-COUNT
           .
       
      ******************************************************************
      * ACCOUNT DATA VALIDATION                                        *
      ******************************************************************
       3000-VALIDATE-ACCOUNT-DATA.
           SET WS-NOT-EOF TO TRUE
           
           IF WS-ACCT-INPUT-STATUS = '35'
               DISPLAY 'NO ACCOUNT RECORDS TO VALIDATE'
               GO TO 3000-EXIT
           END-IF
           
           DISPLAY 'VALIDATING ACCOUNT DATA...'
           
           PERFORM 3100-READ-ACCOUNT
           PERFORM 3200-VALIDATE-ACCOUNT-RECORD
               UNTIL WS-EOF
           
           DISPLAY 'ACCOUNT VALIDATION COMPLETE'
           DISPLAY 'RECORDS VALIDATED: ' WS-ACCT-RECORDS-READ
           DISPLAY 'VALID RECORDS    : ' WS-ACCT-RECORDS-VALID
           DISPLAY 'INVALID RECORDS  : ' WS-ACCT-RECORDS-INVALID
           .
       3000-EXIT.
           EXIT.
       
       3100-READ-ACCOUNT.
           READ ACCOUNT-INPUT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       3200-VALIDATE-ACCOUNT-RECORD.
           ADD 1 TO WS-ACCT-RECORDS-READ
           SET WS-VALID-DATA TO TRUE
           
           PERFORM 3210-VALIDATE-ACCOUNT-NUMBER
           PERFORM 3220-VALIDATE-ACCOUNT-TYPE
           PERFORM 3230-VALIDATE-ACCOUNT-BALANCES
           PERFORM 3240-VALIDATE-ACCOUNT-DATES
           PERFORM 3250-VALIDATE-ACCOUNT-RATES
           
           IF WS-VALID-DATA
               ADD 1 TO WS-ACCT-RECORDS-VALID
           ELSE
               ADD 1 TO WS-ACCT-RECORDS-INVALID
           END-IF
           
           PERFORM 3100-READ-ACCOUNT
           .
       
       3210-VALIDATE-ACCOUNT-NUMBER.
           IF ACCT-NUMBER = ZERO OR ACCT-NUMBER > 999999999999
               MOVE 'A' TO ERR-RECORD-TYPE
               MOVE ACCT-NUMBER TO ERR-RECORD-KEY
               MOVE 'ACCOUNT-NUMBER' TO ERR-FIELD-NAME
               MOVE '2001' TO ERR-ERROR-CODE
               SET ERR-CRITICAL TO TRUE
               MOVE 'INVALID ACCOUNT NUMBER' TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-CRITICAL-ERRORS
               ADD 1 TO WS-NUMERIC-ERRORS
           END-IF
           .
       
       3220-VALIDATE-ACCOUNT-TYPE.
           IF NOT ACCT-CHECKING AND NOT ACCT-SAVINGS AND
              NOT ACCT-MONEY-MARKET AND NOT ACCT-CD AND
              NOT ACCT-LOAN AND NOT ACCT-CREDIT-CARD
               MOVE 'A' TO ERR-RECORD-TYPE
               MOVE ACCT-NUMBER TO ERR-RECORD-KEY
               MOVE 'ACCOUNT-TYPE' TO ERR-FIELD-NAME
               MOVE '2002' TO ERR-ERROR-CODE
               SET ERR-CRITICAL TO TRUE
               MOVE 'INVALID ACCOUNT TYPE' TO ERR-ERROR-DESCRIPTION
               MOVE ACCT-TYPE TO ERR-CURRENT-VALUE
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-CRITICAL-ERRORS
           END-IF
           .
       
       3230-VALIDATE-ACCOUNT-BALANCES.
           IF ACCT-AVAILABLE-BAL > ACCT-CURRENT-BAL
               MOVE 'A' TO ERR-RECORD-TYPE
               MOVE ACCT-NUMBER TO ERR-RECORD-KEY
               MOVE 'AVAILABLE-BALANCE' TO ERR-FIELD-NAME
               MOVE '2003' TO ERR-ERROR-CODE
               SET ERR-MAJOR TO TRUE
               MOVE 'AVAILABLE BALANCE EXCEEDS CURRENT BALANCE' 
                   TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MAJOR-ERRORS
               ADD 1 TO WS-BALANCE-ERRORS
           END-IF
           .
       
       3240-VALIDATE-ACCOUNT-DATES.
           MOVE ACCT-OPEN-YEAR TO WS-YEAR-PART
           MOVE ACCT-OPEN-MONTH TO WS-MONTH-PART
           MOVE ACCT-OPEN-DAY TO WS-DAY-PART
           
           PERFORM 2231-CHECK-DATE-VALIDITY
           
           IF WS-DATE-IS-INVALID
               MOVE 'A' TO ERR-RECORD-TYPE
               MOVE ACCT-NUMBER TO ERR-RECORD-KEY
               MOVE 'OPEN-DATE' TO ERR-FIELD-NAME
               MOVE '2004' TO ERR-ERROR-CODE
               SET ERR-MAJOR TO TRUE
               MOVE 'INVALID ACCOUNT OPEN DATE' 
                   TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               SET WS-INVALID-DATA TO TRUE
               ADD 1 TO WS-MAJOR-ERRORS
               ADD 1 TO WS-DATE-ERRORS
           END-IF
           .
       
       3250-VALIDATE-ACCOUNT-RATES.
           IF ACCT-INTEREST-RATE < ZERO OR ACCT-INTEREST-RATE > 100
               MOVE 'A' TO ERR-RECORD-TYPE
               MOVE ACCT-NUMBER TO ERR-RECORD-KEY
               MOVE 'INTEREST-RATE' TO ERR-FIELD-NAME
               MOVE '2005' TO ERR-ERROR-CODE
               SET ERR-MINOR TO TRUE
               MOVE 'INTEREST RATE OUT OF RANGE' 
                   TO ERR-ERROR-DESCRIPTION
               PERFORM 2900-WRITE-ERROR-DETAIL
               ADD 1 TO WS-MINOR-ERRORS
               ADD 1 TO WS-NUMERIC-ERRORS
           END-IF
           .
       
      ******************************************************************
      * QUALITY METRICS CALCULATION                                    *
      ******************************************************************
       4000-CALCULATE-QUALITY-METRICS.
           DISPLAY 'CALCULATING QUALITY METRICS...'
           
           PERFORM 4100-CALCULATE-CUSTOMER-QUALITY
           PERFORM 4200-CALCULATE-ACCOUNT-QUALITY
           PERFORM 4300-CALCULATE-OVERALL-QUALITY
           PERFORM 4400-WRITE-METRICS-FILE
           
           DISPLAY 'QUALITY METRICS COMPLETE'
           DISPLAY 'OVERALL QUALITY: ' WS-OVERALL-QUALITY-SCORE '%'
           .
       
       4100-CALCULATE-CUSTOMER-QUALITY.
           IF WS-CUST-RECORDS-READ > ZERO
               COMPUTE WS-CUSTOMER-QUALITY-SCORE ROUNDED = 
                   (WS-CUST-RECORDS-VALID / WS-CUST-RECORDS-READ) 
                   * 100
           ELSE
               MOVE 100 TO WS-CUSTOMER-QUALITY-SCORE
           END-IF
           .
       
       4200-CALCULATE-ACCOUNT-QUALITY.
           IF WS-ACCT-RECORDS-READ > ZERO
               COMPUTE WS-ACCOUNT-QUALITY-SCORE ROUNDED = 
                   (WS-ACCT-RECORDS-VALID / WS-ACCT-RECORDS-READ) 
                   * 100
           ELSE
               MOVE 100 TO WS-ACCOUNT-QUALITY-SCORE
           END-IF
           .
       
       4300-CALCULATE-OVERALL-QUALITY.
           COMPUTE WS-OVERALL-QUALITY-SCORE ROUNDED = 
               (WS-CUSTOMER-QUALITY-SCORE + WS-ACCOUNT-QUALITY-SCORE) 
               / 2
           .
       
       4400-WRITE-METRICS-FILE.
           MOVE 'CUSTOMER DATA QUALITY' TO QM-METRIC-NAME
           MOVE WS-CUST-RECORDS-READ TO QM-TOTAL-RECORDS
           MOVE WS-CUST-RECORDS-VALID TO QM-VALID-RECORDS
           MOVE WS-CUST-RECORDS-INVALID TO QM-INVALID-RECORDS
           MOVE WS-CUSTOMER-QUALITY-SCORE TO QM-QUALITY-SCORE
           WRITE QUALITY-METRICS-RECORD
           
           MOVE 'ACCOUNT DATA QUALITY' TO QM-METRIC-NAME
           MOVE WS-ACCT-RECORDS-READ TO QM-TOTAL-RECORDS
           MOVE WS-ACCT-RECORDS-VALID TO QM-VALID-RECORDS
           MOVE WS-ACCT-RECORDS-INVALID TO QM-INVALID-RECORDS
           MOVE WS-ACCOUNT-QUALITY-SCORE TO QM-QUALITY-SCORE
           WRITE QUALITY-METRICS-RECORD
           
           MOVE 'OVERALL DATA QUALITY' TO QM-METRIC-NAME
           COMPUTE QM-TOTAL-RECORDS = 
               WS-CUST-RECORDS-READ + WS-ACCT-RECORDS-READ
           COMPUTE QM-VALID-RECORDS = 
               WS-CUST-RECORDS-VALID + WS-ACCT-RECORDS-VALID
           COMPUTE QM-INVALID-RECORDS = 
               WS-CUST-RECORDS-INVALID + WS-ACCT-RECORDS-INVALID
           MOVE WS-OVERALL-QUALITY-SCORE TO QM-QUALITY-SCORE
           WRITE QUALITY-METRICS-RECORD
           .
       
      ******************************************************************
      * REPORT GENERATION                                              *
      ******************************************************************
       5000-GENERATE-REPORTS.
           DISPLAY 'GENERATING VALIDATION REPORT...'
           PERFORM 5100-WRITE-REPORT-HEADERS
           PERFORM 5200-WRITE-SUMMARY-STATISTICS
           PERFORM 5300-WRITE-ERROR-SUMMARY
           DISPLAY 'REPORT GENERATION COMPLETE'
           .
       
       5100-WRITE-REPORT-HEADERS.
           MOVE '*** DATA VALIDATION REPORT ***' 
               TO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           MOVE SPACES TO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           .
       
       5200-WRITE-SUMMARY-STATISTICS.
           MOVE '=== SUMMARY STATISTICS ===' TO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           MOVE SPACES TO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           
           STRING 'CUSTOMER RECORDS VALIDATED: ' WS-CUST-RECORDS-READ
               DELIMITED BY SIZE
               INTO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           
           STRING 'ACCOUNT RECORDS VALIDATED : ' WS-ACCT-RECORDS-READ
               DELIMITED BY SIZE
               INTO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           
           STRING 'OVERALL QUALITY SCORE     : ' 
                   WS-OVERALL-QUALITY-SCORE '%'
               DELIMITED BY SIZE
               INTO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           .
       
       5300-WRITE-ERROR-SUMMARY.
           MOVE SPACES TO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           MOVE '=== ERROR SUMMARY ===' TO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           MOVE SPACES TO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           
           STRING 'CRITICAL ERRORS: ' WS-CRITICAL-ERRORS
               DELIMITED BY SIZE
               INTO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           
           STRING 'MAJOR ERRORS   : ' WS-MAJOR-ERRORS
               DELIMITED BY SIZE
               INTO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           
           STRING 'MINOR ERRORS   : ' WS-MINOR-ERRORS
               DELIMITED BY SIZE
               INTO VALIDATION-REPORT-LINE
           WRITE VALIDATION-REPORT-LINE
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       6000-FINALIZATION.
           PERFORM 6100-CLOSE-FILES
           PERFORM 6200-DISPLAY-SUMMARY
           .
       
       6100-CLOSE-FILES.
           CLOSE CUSTOMER-INPUT
                 ACCOUNT-INPUT
                 VALIDATION-REPORT
                 ERROR-DETAIL-FILE
                 DATA-QUALITY-METRICS
           .
       
       6200-DISPLAY-SUMMARY.
           DISPLAY '*** DATA VALIDATION COMPLETE ***'
           DISPLAY 'TOTAL RECORDS VALIDATED: ' 
               WS-CUST-RECORDS-READ + WS-ACCT-RECORDS-READ
           DISPLAY 'OVERALL QUALITY SCORE  : ' 
               WS-OVERALL-QUALITY-SCORE '%'
           DISPLAY 'TOTAL ERRORS           : ' WS-ERROR-COUNT
           
           IF WS-OVERALL-QUALITY-SCORE < WS-MIN-QUALITY-THRESHOLD
               MOVE 4 TO RETURN-CODE
           ELSE IF WS-ERROR-COUNT > ZERO
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
