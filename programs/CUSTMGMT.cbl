       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTMGMT.
      ******************************************************************
      * PROGRAM NAME: CUSTMGMT                                         *
      * DESCRIPTION:  CUSTOMER MANAGEMENT SYSTEM                       *
      *               HANDLES CUSTOMER RECORD MAINTENANCE              *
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
           SELECT CUSTOMER-FILE
               ASSIGN TO "CUSTMAS"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CUST-ID
               ALTERNATE RECORD KEY IS CUST-SSN WITH DUPLICATES
               FILE STATUS IS WS-CUST-FILE-STATUS.
           
           SELECT CUSTOMER-TRANS-FILE
               ASSIGN TO "CUSTTRAN"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-TRAN-FILE-STATUS.
           
           SELECT ERROR-REPORT-FILE
               ASSIGN TO "ERRORRPT"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-ERROR-FILE-STATUS.
           
           SELECT AUDIT-LOG-FILE
               ASSIGN TO "AUDITLOG"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-AUDIT-FILE-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  CUSTOMER-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 650 CHARACTERS.
       COPY CUSTOMER-REC.
       
       FD  CUSTOMER-TRANS-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 700 CHARACTERS.
       01  CUSTOMER-TRANSACTION-RECORD.
           05  TRAN-TYPE                   PIC X(01).
               88  TRAN-ADD                VALUE 'A'.
               88  TRAN-UPDATE             VALUE 'U'.
               88  TRAN-DELETE             VALUE 'D'.
               88  TRAN-INQUIRY            VALUE 'I'.
           05  TRAN-CUSTOMER-DATA.
               10  TRAN-CUST-ID            PIC 9(10).
               10  TRAN-BRANCH-CODE        PIC X(04).
               10  TRAN-LAST-NAME          PIC X(30).
               10  TRAN-FIRST-NAME         PIC X(30).
               10  TRAN-MIDDLE-NAME        PIC X(30).
               10  TRAN-BIRTH-DATE         PIC 9(08).
               10  TRAN-GENDER             PIC X(01).
               10  TRAN-SSN                PIC 9(09).
               10  TRAN-ADDR-LINE1         PIC X(50).
               10  TRAN-ADDR-LINE2         PIC X(50).
               10  TRAN-CITY               PIC X(30).
               10  TRAN-STATE              PIC X(02).
               10  TRAN-ZIP                PIC X(10).
               10  TRAN-COUNTRY            PIC X(03).
               10  TRAN-PHONE-HOME         PIC X(15).
               10  TRAN-PHONE-MOBILE       PIC X(15).
               10  TRAN-PHONE-WORK         PIC X(15).
               10  TRAN-EMAIL              PIC X(60).
               10  TRAN-STATUS             PIC X(01).
               10  TRAN-RATING             PIC X(01).
               10  TRAN-CREDIT-LIMIT       PIC 9(09)V99.
               10  TRAN-PREF-CONTACT       PIC X(01).
               10  TRAN-MARKETING-FLAG     PIC X(01).
               10  TRAN-NEWSLETTER-FLAG    PIC X(01).
               10  TRAN-LANGUAGE           PIC X(02).
               10  TRAN-USER-ID            PIC X(08).
           05  FILLER                      PIC X(100).
       
       FD  ERROR-REPORT-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 132 CHARACTERS.
       01  ERROR-REPORT-RECORD             PIC X(132).
       
       FD  AUDIT-LOG-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  AUDIT-LOG-RECORD.
           05  AUDIT-DATE-TIME             PIC X(14).
           05  AUDIT-USER-ID               PIC X(08).
           05  AUDIT-PROGRAM-ID            PIC X(08).
           05  AUDIT-ACTION                PIC X(10).
           05  AUDIT-RECORD-KEY            PIC X(20).
           05  AUDIT-STATUS                PIC X(10).
           05  AUDIT-MESSAGE               PIC X(130).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-CUST-FILE-STATUS         PIC X(02) VALUE SPACES.
           05  WS-TRAN-FILE-STATUS         PIC X(02) VALUE SPACES.
           05  WS-ERROR-FILE-STATUS        PIC X(02) VALUE SPACES.
           05  WS-AUDIT-FILE-STATUS        PIC X(02) VALUE SPACES.
       
       01  WS-CUSTOMER-WORK-AREA.
           05  WS-CUST-ID-SAVE             PIC 9(10).
           05  WS-PREV-CUST-ID             PIC 9(10).
           05  WS-DUPLICATE-FLAG           PIC X(01) VALUE 'N'.
               88  WS-DUPLICATE-FOUND      VALUE 'Y'.
               88  WS-NO-DUPLICATE         VALUE 'N'.
       
       01  WS-VALIDATION-FLAGS.
           05  WS-NAME-VALID               PIC X(01) VALUE 'Y'.
           05  WS-SSN-VALID                PIC X(01) VALUE 'Y'.
           05  WS-DATE-VALID               PIC X(01) VALUE 'Y'.
           05  WS-PHONE-VALID              PIC X(01) VALUE 'Y'.
           05  WS-EMAIL-VALID              PIC X(01) VALUE 'Y'.
           05  WS-ADDRESS-VALID            PIC X(01) VALUE 'Y'.
           05  WS-CREDIT-VALID             PIC X(01) VALUE 'Y'.
       
       01  WS-TRANSACTION-COUNTERS.
           05  WS-TRAN-READ-COUNT          PIC 9(09) COMP VALUE ZERO.
           05  WS-ADD-SUCCESS-COUNT        PIC 9(09) COMP VALUE ZERO.
           05  WS-ADD-ERROR-COUNT          PIC 9(07) COMP VALUE ZERO.
           05  WS-UPDATE-SUCCESS-COUNT     PIC 9(09) COMP VALUE ZERO.
           05  WS-UPDATE-ERROR-COUNT       PIC 9(07) COMP VALUE ZERO.
           05  WS-DELETE-SUCCESS-COUNT     PIC 9(09) COMP VALUE ZERO.
           05  WS-DELETE-ERROR-COUNT       PIC 9(07) COMP VALUE ZERO.
           05  WS-INQUIRY-COUNT            PIC 9(09) COMP VALUE ZERO.
       
       01  WS-ERROR-REPORT-HEADER.
           05  FILLER                      PIC X(50) VALUE
               '*** CUSTOMER MANAGEMENT ERROR REPORT ***'.
           05  FILLER                      PIC X(82) VALUE SPACES.
       
       01  WS-ERROR-REPORT-LINE.
           05  ERR-LINE-TYPE               PIC X(10).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  ERR-LINE-CUST-ID            PIC Z(9)9.
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  ERR-LINE-MESSAGE            PIC X(80).
           05  FILLER                      PIC X(28) VALUE SPACES.
       
       01  WS-SUMMARY-LINE.
           05  SUMM-LABEL                  PIC X(30).
           05  FILLER                      PIC X(02) VALUE SPACES.
           05  SUMM-COUNT                  PIC ZZZ,ZZZ,ZZ9.
           05  FILLER                      PIC X(88) VALUE SPACES.
       
       01  WS-DATE-WORK-FIELDS.
           05  WS-BIRTH-DATE-NUM           PIC 9(08).
           05  WS-BIRTH-YEAR               PIC 9(04).
           05  WS-BIRTH-MONTH              PIC 9(02).
           05  WS-BIRTH-DAY                PIC 9(02).
           05  WS-AGE                      PIC 9(03).
           05  WS-MIN-AGE                  PIC 9(03) VALUE 18.
           05  WS-MAX-AGE                  PIC 9(03) VALUE 120.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'CUSTMGMT'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
           05  WS-MIN-CREDIT-LIMIT         PIC 9(07) VALUE 1000.
           05  WS-MAX-CREDIT-LIMIT         PIC 9(09) VALUE 100000000.
           05  WS-DEFAULT-CREDIT-LIMIT     PIC 9(07) VALUE 5000.
       
       01  WS-AUDIT-WORK-AREA.
           05  WS-AUDIT-DATE-TIME.
               10  WS-AUDIT-YEAR           PIC 9(04).
               10  WS-AUDIT-MONTH          PIC 9(02).
               10  WS-AUDIT-DAY            PIC 9(02).
               10  WS-AUDIT-HOUR           PIC 9(02).
               10  WS-AUDIT-MINUTE         PIC 9(02).
               10  WS-AUDIT-SECOND         PIC 9(02).
           05  WS-AUDIT-ACTION-TEXT        PIC X(10).
           05  WS-AUDIT-KEY-TEXT           PIC X(20).
       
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
           
           MOVE 'CUSTMGMT' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           MOVE WS-CURR-YEAR TO WS-RUN-YEAR
           MOVE WS-CURR-MONTH TO WS-RUN-MONTH
           MOVE WS-CURR-DAY TO WS-RUN-DAY
           MOVE WS-CURR-HOUR TO WS-RUN-HOUR
           MOVE WS-CURR-MINUTE TO WS-RUN-MINUTE
           MOVE WS-CURR-SECOND TO WS-RUN-SECOND
           
           PERFORM 1100-OPEN-FILES
           PERFORM 1200-WRITE-REPORT-HEADERS
           PERFORM 1300-WRITE-AUDIT-START
           .
       
       1100-OPEN-FILES.
           OPEN INPUT CUSTOMER-TRANS-FILE
           IF WS-TRAN-FILE-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING TRANSACTION FILE: '
                       WS-TRAN-FILE-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN I-O CUSTOMER-FILE
           IF WS-CUST-FILE-STATUS NOT = '00' AND
              WS-CUST-FILE-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING CUSTOMER FILE: '
                       WS-CUST-FILE-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           IF WS-CUST-FILE-STATUS = '35'
               CLOSE CUSTOMER-FILE
               OPEN OUTPUT CUSTOMER-FILE
               CLOSE CUSTOMER-FILE
               OPEN I-O CUSTOMER-FILE
           END-IF
           
           OPEN OUTPUT ERROR-REPORT-FILE
           IF WS-ERROR-FILE-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING ERROR REPORT FILE: '
                       WS-ERROR-FILE-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN EXTEND AUDIT-LOG-FILE
           IF WS-AUDIT-FILE-STATUS NOT = '00' AND
              WS-AUDIT-FILE-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING AUDIT LOG FILE: '
                       WS-AUDIT-FILE-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           IF WS-AUDIT-FILE-STATUS = '35'
               CLOSE AUDIT-LOG-FILE
               OPEN OUTPUT AUDIT-LOG-FILE
               CLOSE AUDIT-LOG-FILE
               OPEN EXTEND AUDIT-LOG-FILE
           END-IF
           .
       
       1200-WRITE-REPORT-HEADERS.
           WRITE ERROR-REPORT-RECORD FROM WS-ERROR-REPORT-HEADER
           MOVE SPACES TO ERROR-REPORT-RECORD
           WRITE ERROR-REPORT-RECORD
           .
       
       1300-WRITE-AUDIT-START.
           MOVE WS-CURRENT-DATE-TIME TO WS-AUDIT-DATE-TIME
           MOVE 'SYSTEM' TO AUDIT-USER-ID
           MOVE WS-PROGRAM-ID TO AUDIT-PROGRAM-ID
           MOVE 'START' TO AUDIT-ACTION
           MOVE SPACES TO AUDIT-RECORD-KEY
           MOVE 'SUCCESS' TO AUDIT-STATUS
           MOVE 'CUSTOMER MANAGEMENT PROGRAM STARTED' 
               TO AUDIT-MESSAGE
           WRITE AUDIT-LOG-RECORD
           .
       
      ******************************************************************
      * TRANSACTION PROCESSING SECTION                                 *
      ******************************************************************
       2000-PROCESS-TRANSACTIONS.
           PERFORM 2100-READ-TRANSACTION
           IF NOT WS-EOF
               PERFORM 2200-VALIDATE-TRANSACTION
               IF WS-VALID-DATA
                   EVALUATE TRUE
                       WHEN TRAN-ADD
                           PERFORM 2300-PROCESS-ADD
                       WHEN TRAN-UPDATE
                           PERFORM 2400-PROCESS-UPDATE
                       WHEN TRAN-DELETE
                           PERFORM 2500-PROCESS-DELETE
                       WHEN TRAN-INQUIRY
                           PERFORM 2600-PROCESS-INQUIRY
                       WHEN OTHER
                           PERFORM 2700-WRITE-ERROR
                   END-EVALUATE
               ELSE
                   PERFORM 2700-WRITE-ERROR
               END-IF
           END-IF
           .
       
       2100-READ-TRANSACTION.
           READ CUSTOMER-TRANS-FILE
               AT END
                   SET WS-EOF TO TRUE
               NOT AT END
                   ADD 1 TO WS-TRAN-READ-COUNT
           END-READ
           .
       
       2200-VALIDATE-TRANSACTION.
           SET WS-VALID-DATA TO TRUE
           
           IF TRAN-CUST-ID = ZERO OR TRAN-CUST-ID > 9999999999
               SET WS-INVALID-DATA TO TRUE
               MOVE 'INVALID CUSTOMER ID' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           
           IF TRAN-LAST-NAME = SPACES
               SET WS-INVALID-DATA TO TRUE
               MOVE 'LAST NAME REQUIRED' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           
           IF TRAN-FIRST-NAME = SPACES
               SET WS-INVALID-DATA TO TRUE
               MOVE 'FIRST NAME REQUIRED' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           
           IF TRAN-SSN NOT NUMERIC OR TRAN-SSN = ZERO
               SET WS-INVALID-DATA TO TRUE
               MOVE 'INVALID SOCIAL SECURITY NUMBER' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           
           IF TRAN-BIRTH-DATE NOT NUMERIC
               SET WS-INVALID-DATA TO TRUE
               MOVE 'INVALID BIRTH DATE' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           ELSE
               PERFORM 2210-VALIDATE-BIRTH-DATE
           END-IF
           
           IF TRAN-EMAIL NOT = SPACES
               PERFORM 2220-VALIDATE-EMAIL
           END-IF
           
           IF TRAN-CREDIT-LIMIT < WS-MIN-CREDIT-LIMIT OR
              TRAN-CREDIT-LIMIT > WS-MAX-CREDIT-LIMIT
               SET WS-INVALID-DATA TO TRUE
               MOVE 'CREDIT LIMIT OUT OF RANGE' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           .
       
       2210-VALIDATE-BIRTH-DATE.
           MOVE TRAN-BIRTH-DATE TO WS-BIRTH-DATE-NUM
           DIVIDE WS-BIRTH-DATE-NUM BY 10000 GIVING WS-BIRTH-YEAR
           COMPUTE WS-BIRTH-MONTH = 
               FUNCTION MOD((WS-BIRTH-DATE-NUM / 100), 100)
           COMPUTE WS-BIRTH-DAY = 
               FUNCTION MOD(WS-BIRTH-DATE-NUM, 100)
           
           IF WS-BIRTH-YEAR < 1900 OR WS-BIRTH-YEAR > WS-CURR-YEAR
               SET WS-INVALID-DATA TO TRUE
               MOVE 'BIRTH YEAR OUT OF RANGE' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           
           IF WS-BIRTH-MONTH < 1 OR WS-BIRTH-MONTH > 12
               SET WS-INVALID-DATA TO TRUE
               MOVE 'INVALID BIRTH MONTH' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           
           IF WS-BIRTH-DAY < 1 OR WS-BIRTH-DAY > 31
               SET WS-INVALID-DATA TO TRUE
               MOVE 'INVALID BIRTH DAY' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           
           COMPUTE WS-AGE = WS-CURR-YEAR - WS-BIRTH-YEAR
           IF WS-AGE < WS-MIN-AGE OR WS-AGE > WS-MAX-AGE
               SET WS-INVALID-DATA TO TRUE
               MOVE 'AGE OUT OF ACCEPTABLE RANGE' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           .
       
       2220-VALIDATE-EMAIL.
           IF TRAN-EMAIL NOT CONTAINS '@'
               SET WS-INVALID-DATA TO TRUE
               MOVE 'INVALID EMAIL FORMAT' TO WS-ERROR-TEXT
               PERFORM 2700-WRITE-ERROR
           END-IF
           .
       
       2300-PROCESS-ADD.
           MOVE TRAN-CUST-ID TO CUST-ID
           
           READ CUSTOMER-FILE
               INVALID KEY
                   PERFORM 2310-ADD-CUSTOMER-RECORD
               NOT INVALID KEY
                   MOVE 'CUSTOMER ALREADY EXISTS' TO WS-ERROR-TEXT
                   ADD 1 TO WS-ADD-ERROR-COUNT
                   PERFORM 2700-WRITE-ERROR
           END-READ
           .
       
       2310-ADD-CUSTOMER-RECORD.
           INITIALIZE CUSTOMER-RECORD
           
           MOVE TRAN-CUST-ID TO CUST-ID
           MOVE TRAN-BRANCH-CODE TO CUST-BRANCH-CODE
           MOVE TRAN-LAST-NAME TO CUST-LAST-NAME
           MOVE TRAN-FIRST-NAME TO CUST-FIRST-NAME
           MOVE TRAN-MIDDLE-NAME TO CUST-MIDDLE-NAME
           MOVE TRAN-GENDER TO CUST-GENDER
           MOVE TRAN-SSN TO CUST-SSN
           
           MOVE WS-BIRTH-YEAR TO CUST-BIRTH-YEAR
           MOVE WS-BIRTH-MONTH TO CUST-BIRTH-MONTH
           MOVE WS-BIRTH-DAY TO CUST-BIRTH-DAY
           
           MOVE TRAN-ADDR-LINE1 TO CUST-ADDRESS-LINE1
           MOVE TRAN-ADDR-LINE2 TO CUST-ADDRESS-LINE2
           MOVE TRAN-CITY TO CUST-CITY
           MOVE TRAN-STATE TO CUST-STATE
           MOVE TRAN-ZIP TO CUST-ZIP-CODE
           MOVE TRAN-COUNTRY TO CUST-COUNTRY
           MOVE TRAN-PHONE-HOME TO CUST-PHONE-HOME
           MOVE TRAN-PHONE-MOBILE TO CUST-PHONE-MOBILE
           MOVE TRAN-PHONE-WORK TO CUST-PHONE-WORK
           MOVE TRAN-EMAIL TO CUST-EMAIL
           
           MOVE TRAN-STATUS TO CUST-STATUS
           IF CUST-STATUS = SPACES
               SET CUST-ACTIVE TO TRUE
           END-IF
           
           MOVE WS-CURR-YEAR TO CUST-OPEN-YEAR
           MOVE WS-CURR-MONTH TO CUST-OPEN-MONTH
           MOVE WS-CURR-DAY TO CUST-OPEN-DAY
           
           MOVE TRAN-RATING TO CUST-RATING
           IF CUST-RATING = SPACES
               SET CUST-GOOD TO TRUE
           END-IF
           
           MOVE TRAN-CREDIT-LIMIT TO CUST-CREDIT-LIMIT
           MOVE ZERO TO CUST-BALANCE
           MOVE ZERO TO CUST-YTD-PURCHASES
           MOVE ZERO TO CUST-LTD-PURCHASES
           
           MOVE TRAN-PREF-CONTACT TO CUST-PREFERRED-CONTACT
           MOVE TRAN-MARKETING-FLAG TO CUST-MARKETING-FLAG
           MOVE TRAN-NEWSLETTER-FLAG TO CUST-NEWSLETTER-FLAG
           MOVE TRAN-LANGUAGE TO CUST-LANGUAGE
           
           MOVE WS-CURR-YEAR TO CUST-CREATE-YEAR
           MOVE WS-CURR-MONTH TO CUST-CREATE-MONTH
           MOVE WS-CURR-DAY TO CUST-CREATE-DAY
           MOVE WS-CURR-HOUR TO CUST-CREATE-HOUR
           MOVE WS-CURR-MINUTE TO CUST-CREATE-MIN
           MOVE WS-CURR-SECOND TO CUST-CREATE-SEC
           MOVE TRAN-USER-ID TO CUST-CREATE-USER
           
           MOVE 1 TO CUST-UPDATE-COUNT
           
           WRITE CUSTOMER-RECORD
               INVALID KEY
                   MOVE 'ERROR ADDING CUSTOMER RECORD' TO WS-ERROR-TEXT
                   ADD 1 TO WS-ADD-ERROR-COUNT
                   PERFORM 2700-WRITE-ERROR
               NOT INVALID KEY
                   ADD 1 TO WS-ADD-SUCCESS-COUNT
                   PERFORM 2800-WRITE-AUDIT-SUCCESS
           END-WRITE
           .
       
       2400-PROCESS-UPDATE.
           MOVE TRAN-CUST-ID TO CUST-ID
           
           READ CUSTOMER-FILE
               INVALID KEY
                   MOVE 'CUSTOMER NOT FOUND FOR UPDATE' 
                       TO WS-ERROR-TEXT
                   ADD 1 TO WS-UPDATE-ERROR-COUNT
                   PERFORM 2700-WRITE-ERROR
               NOT INVALID KEY
                   PERFORM 2410-UPDATE-CUSTOMER-RECORD
           END-READ
           .
       
       2410-UPDATE-CUSTOMER-RECORD.
           IF TRAN-LAST-NAME NOT = SPACES
               MOVE TRAN-LAST-NAME TO CUST-LAST-NAME
           END-IF
           
           IF TRAN-FIRST-NAME NOT = SPACES
               MOVE TRAN-FIRST-NAME TO CUST-FIRST-NAME
           END-IF
           
           IF TRAN-MIDDLE-NAME NOT = SPACES
               MOVE TRAN-MIDDLE-NAME TO CUST-MIDDLE-NAME
           END-IF
           
           IF TRAN-ADDR-LINE1 NOT = SPACES
               MOVE TRAN-ADDR-LINE1 TO CUST-ADDRESS-LINE1
           END-IF
           
           IF TRAN-ADDR-LINE2 NOT = SPACES
               MOVE TRAN-ADDR-LINE2 TO CUST-ADDRESS-LINE2
           END-IF
           
           IF TRAN-CITY NOT = SPACES
               MOVE TRAN-CITY TO CUST-CITY
           END-IF
           
           IF TRAN-STATE NOT = SPACES
               MOVE TRAN-STATE TO CUST-STATE
           END-IF
           
           IF TRAN-ZIP NOT = SPACES
               MOVE TRAN-ZIP TO CUST-ZIP-CODE
           END-IF
           
           IF TRAN-PHONE-HOME NOT = SPACES
               MOVE TRAN-PHONE-HOME TO CUST-PHONE-HOME
           END-IF
           
           IF TRAN-PHONE-MOBILE NOT = SPACES
               MOVE TRAN-PHONE-MOBILE TO CUST-PHONE-MOBILE
           END-IF
           
           IF TRAN-PHONE-WORK NOT = SPACES
               MOVE TRAN-PHONE-WORK TO CUST-PHONE-WORK
           END-IF
           
           IF TRAN-EMAIL NOT = SPACES
               MOVE TRAN-EMAIL TO CUST-EMAIL
           END-IF
           
           IF TRAN-STATUS NOT = SPACES
               MOVE TRAN-STATUS TO CUST-STATUS
           END-IF
           
           IF TRAN-RATING NOT = SPACES
               MOVE TRAN-RATING TO CUST-RATING
           END-IF
           
           IF TRAN-CREDIT-LIMIT NOT = ZERO
               MOVE TRAN-CREDIT-LIMIT TO CUST-CREDIT-LIMIT
           END-IF
           
           MOVE WS-CURR-YEAR TO CUST-UPDATE-YEAR
           MOVE WS-CURR-MONTH TO CUST-UPDATE-MONTH
           MOVE WS-CURR-DAY TO CUST-UPDATE-DAY
           MOVE WS-CURR-HOUR TO CUST-UPDATE-HOUR
           MOVE WS-CURR-MINUTE TO CUST-UPDATE-MIN
           MOVE WS-CURR-SECOND TO CUST-UPDATE-SEC
           MOVE TRAN-USER-ID TO CUST-UPDATE-USER
           ADD 1 TO CUST-UPDATE-COUNT
           
           REWRITE CUSTOMER-RECORD
               INVALID KEY
                   MOVE 'ERROR UPDATING CUSTOMER RECORD' 
                       TO WS-ERROR-TEXT
                   ADD 1 TO WS-UPDATE-ERROR-COUNT
                   PERFORM 2700-WRITE-ERROR
               NOT INVALID KEY
                   ADD 1 TO WS-UPDATE-SUCCESS-COUNT
                   PERFORM 2800-WRITE-AUDIT-SUCCESS
           END-REWRITE
           .
       
       2500-PROCESS-DELETE.
           MOVE TRAN-CUST-ID TO CUST-ID
           
           READ CUSTOMER-FILE
               INVALID KEY
                   MOVE 'CUSTOMER NOT FOUND FOR DELETE' 
                       TO WS-ERROR-TEXT
                   ADD 1 TO WS-DELETE-ERROR-COUNT
                   PERFORM 2700-WRITE-ERROR
               NOT INVALID KEY
                   PERFORM 2510-DELETE-CUSTOMER-RECORD
           END-READ
           .
       
       2510-DELETE-CUSTOMER-RECORD.
           IF CUST-BALANCE NOT = ZERO
               MOVE 'CANNOT DELETE CUSTOMER WITH OUTSTANDING BALANCE' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-DELETE-ERROR-COUNT
               PERFORM 2700-WRITE-ERROR
           ELSE
               DELETE CUSTOMER-FILE
                   INVALID KEY
                       MOVE 'ERROR DELETING CUSTOMER RECORD' 
                           TO WS-ERROR-TEXT
                       ADD 1 TO WS-DELETE-ERROR-COUNT
                       PERFORM 2700-WRITE-ERROR
                   NOT INVALID KEY
                       ADD 1 TO WS-DELETE-SUCCESS-COUNT
                       PERFORM 2800-WRITE-AUDIT-SUCCESS
               END-DELETE
           END-IF
           .
       
       2600-PROCESS-INQUIRY.
           MOVE TRAN-CUST-ID TO CUST-ID
           
           READ CUSTOMER-FILE
               INVALID KEY
                   MOVE 'CUSTOMER NOT FOUND' TO WS-ERROR-TEXT
                   PERFORM 2700-WRITE-ERROR
               NOT INVALID KEY
                   ADD 1 TO WS-INQUIRY-COUNT
                   DISPLAY 'CUSTOMER: ' CUST-LAST-NAME ', ' 
                           CUST-FIRST-NAME
                   DISPLAY 'STATUS: ' CUST-STATUS
                   DISPLAY 'BALANCE: ' CUST-BALANCE
           END-READ
           .
       
       2700-WRITE-ERROR.
           MOVE 'ERROR' TO ERR-LINE-TYPE
           MOVE TRAN-CUST-ID TO ERR-LINE-CUST-ID
           MOVE WS-ERROR-TEXT TO ERR-LINE-MESSAGE
           WRITE ERROR-REPORT-RECORD FROM WS-ERROR-REPORT-LINE
           ADD 1 TO WS-ERROR-COUNT
           .
       
       2800-WRITE-AUDIT-SUCCESS.
           ACCEPT WS-AUDIT-DATE-TIME FROM DATE YYYYMMDD
           MOVE TRAN-USER-ID TO AUDIT-USER-ID
           MOVE WS-PROGRAM-ID TO AUDIT-PROGRAM-ID
           
           IF TRAN-ADD
               MOVE 'ADD' TO AUDIT-ACTION
           ELSE IF TRAN-UPDATE
               MOVE 'UPDATE' TO AUDIT-ACTION
           ELSE IF TRAN-DELETE
               MOVE 'DELETE' TO AUDIT-ACTION
           ELSE
               MOVE 'INQUIRY' TO AUDIT-ACTION
           END-IF
           
           MOVE TRAN-CUST-ID TO AUDIT-RECORD-KEY
           MOVE 'SUCCESS' TO AUDIT-STATUS
           MOVE SPACES TO AUDIT-MESSAGE
           WRITE AUDIT-LOG-RECORD
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       3000-FINALIZATION.
           PERFORM 3100-WRITE-SUMMARY-REPORT
           PERFORM 3200-WRITE-AUDIT-END
           PERFORM 3300-CLOSE-FILES
           PERFORM 3400-DISPLAY-FINAL-TOTALS
           .
       
       3100-WRITE-SUMMARY-REPORT.
           MOVE SPACES TO ERROR-REPORT-RECORD
           WRITE ERROR-REPORT-RECORD
           MOVE '*** PROCESSING SUMMARY ***' TO ERROR-REPORT-RECORD
           WRITE ERROR-REPORT-RECORD
           MOVE SPACES TO ERROR-REPORT-RECORD
           WRITE ERROR-REPORT-RECORD
           
           MOVE 'TRANSACTIONS READ:' TO SUMM-LABEL
           MOVE WS-TRAN-READ-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           
           MOVE 'SUCCESSFUL ADDITIONS:' TO SUMM-LABEL
           MOVE WS-ADD-SUCCESS-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           
           MOVE 'FAILED ADDITIONS:' TO SUMM-LABEL
           MOVE WS-ADD-ERROR-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           
           MOVE 'SUCCESSFUL UPDATES:' TO SUMM-LABEL
           MOVE WS-UPDATE-SUCCESS-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           
           MOVE 'FAILED UPDATES:' TO SUMM-LABEL
           MOVE WS-UPDATE-ERROR-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           
           MOVE 'SUCCESSFUL DELETIONS:' TO SUMM-LABEL
           MOVE WS-DELETE-SUCCESS-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           
           MOVE 'FAILED DELETIONS:' TO SUMM-LABEL
           MOVE WS-DELETE-ERROR-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           
           MOVE 'INQUIRIES PROCESSED:' TO SUMM-LABEL
           MOVE WS-INQUIRY-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           
           MOVE 'TOTAL ERRORS:' TO SUMM-LABEL
           MOVE WS-ERROR-COUNT TO SUMM-COUNT
           WRITE ERROR-REPORT-RECORD FROM WS-SUMMARY-LINE
           .
       
       3200-WRITE-AUDIT-END.
           ACCEPT WS-AUDIT-DATE-TIME FROM DATE YYYYMMDD
           MOVE 'SYSTEM' TO AUDIT-USER-ID
           MOVE WS-PROGRAM-ID TO AUDIT-PROGRAM-ID
           MOVE 'END' TO AUDIT-ACTION
           MOVE SPACES TO AUDIT-RECORD-KEY
           MOVE 'SUCCESS' TO AUDIT-STATUS
           MOVE 'CUSTOMER MANAGEMENT PROGRAM ENDED' TO AUDIT-MESSAGE
           WRITE AUDIT-LOG-RECORD
           .
       
       3300-CLOSE-FILES.
           CLOSE CUSTOMER-FILE
                 CUSTOMER-TRANS-FILE
                 ERROR-REPORT-FILE
                 AUDIT-LOG-FILE
           .
       
       3400-DISPLAY-FINAL-TOTALS.
           DISPLAY '*** CUSTOMER MANAGEMENT PROCESSING COMPLETE ***'
           DISPLAY 'TRANSACTIONS PROCESSED: ' WS-TRAN-READ-COUNT
           DISPLAY 'SUCCESSFUL ADDITIONS  : ' WS-ADD-SUCCESS-COUNT
           DISPLAY 'SUCCESSFUL UPDATES    : ' WS-UPDATE-SUCCESS-COUNT
           DISPLAY 'SUCCESSFUL DELETIONS  : ' WS-DELETE-SUCCESS-COUNT
           DISPLAY 'TOTAL ERRORS          : ' WS-ERROR-COUNT
           
           IF WS-ERROR-COUNT > ZERO
               MOVE 8 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
