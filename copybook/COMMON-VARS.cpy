      ******************************************************************
      * COMMON VARIABLES COPYBOOK                                      *
      * DESCRIPTION: COMMON WORKING STORAGE VARIABLES                  *
      * DATE CREATED: 2025-12-09                                       *
      ******************************************************************
       01  WS-COMMON-FLAGS.
           05  WS-EOF-FLAG                 PIC X(01) VALUE 'N'.
               88  WS-EOF                  VALUE 'Y'.
               88  WS-NOT-EOF              VALUE 'N'.
           05  WS-ERROR-FLAG               PIC X(01) VALUE 'N'.
               88  WS-ERROR-FOUND          VALUE 'Y'.
               88  WS-NO-ERROR             VALUE 'N'.
           05  WS-VALID-FLAG               PIC X(01) VALUE 'Y'.
               88  WS-VALID-DATA           VALUE 'Y'.
               88  WS-INVALID-DATA         VALUE 'N'.
           05  WS-FOUND-FLAG               PIC X(01) VALUE 'N'.
               88  WS-RECORD-FOUND         VALUE 'Y'.
               88  WS-RECORD-NOT-FOUND     VALUE 'N'.
           05  WS-UPDATE-FLAG              PIC X(01) VALUE 'N'.
               88  WS-UPDATE-REQUIRED      VALUE 'Y'.
               88  WS-NO-UPDATE            VALUE 'N'.

       01  WS-COMMON-COUNTERS.
           05  WS-RECORD-COUNT             PIC 9(09) VALUE ZERO.
           05  WS-ERROR-COUNT              PIC 9(07) VALUE ZERO.
           05  WS-UPDATE-COUNT             PIC 9(09) VALUE ZERO.
           05  WS-INSERT-COUNT             PIC 9(09) VALUE ZERO.
           05  WS-DELETE-COUNT             PIC 9(09) VALUE ZERO.
           05  WS-SKIP-COUNT               PIC 9(09) VALUE ZERO.
           05  WS-PROCESS-COUNT            PIC 9(09) VALUE ZERO.

       01  WS-COMMON-TOTALS.
           05  WS-TOTAL-AMOUNT             PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-DEBIT-TOTAL              PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-CREDIT-TOTAL             PIC S9(13)V99 COMP-3 VALUE ZERO.
           05  WS-FEE-TOTAL                PIC S9(11)V99 COMP-3 VALUE ZERO.
           05  WS-INTEREST-TOTAL           PIC S9(11)V99 COMP-3 VALUE ZERO.

       01  WS-CURRENT-DATE-TIME.
           05  WS-CURRENT-DATE.
               10  WS-CURR-YEAR            PIC 9(04).
               10  WS-CURR-MONTH           PIC 9(02).
               10  WS-CURR-DAY             PIC 9(02).
           05  WS-CURRENT-TIME.
               10  WS-CURR-HOUR            PIC 9(02).
               10  WS-CURR-MINUTE          PIC 9(02).
               10  WS-CURR-SECOND          PIC 9(02).
               10  WS-CURR-MILLISEC        PIC 9(02).

       01  WS-DISPLAY-DATE.
           05  WS-DISP-MONTH               PIC 99.
           05  FILLER                      PIC X VALUE '/'.
           05  WS-DISP-DAY                 PIC 99.
           05  FILLER                      PIC X VALUE '/'.
           05  WS-DISP-YEAR                PIC 9999.

       01  WS-RETURN-CODES.
           05  WS-RETURN-CODE              PIC S9(04) COMP VALUE ZERO.
               88  WS-SUCCESS              VALUE ZERO.
               88  WS-WARNING              VALUE 4.
               88  WS-ERROR                VALUE 8.
               88  WS-SEVERE-ERROR         VALUE 12.
               88  WS-FATAL-ERROR          VALUE 16.
           05  WS-FILE-STATUS              PIC X(02) VALUE SPACES.
               88  WS-FILE-SUCCESS         VALUE '00'.
               88  WS-FILE-EOF             VALUE '10'.
               88  WS-FILE-NOT-FOUND       VALUE '35'.
               88  WS-FILE-ERROR           VALUE '30' THRU '99'.
           05  WS-SQL-CODE                 PIC S9(09) COMP VALUE ZERO.
               88  WS-SQL-SUCCESS          VALUE ZERO.
               88  WS-SQL-NOT-FOUND        VALUE +100.
               88  WS-SQL-ERROR            VALUE -1 THRU -999999.

       01  WS-ERROR-MESSAGE.
           05  WS-ERROR-MODULE             PIC X(08) VALUE SPACES.
           05  WS-ERROR-PARAGRAPH          PIC X(30) VALUE SPACES.
           05  WS-ERROR-SEVERITY           PIC X(01) VALUE SPACES.
               88  WS-ERR-INFO             VALUE 'I'.
               88  WS-ERR-WARNING          VALUE 'W'.
               88  WS-ERR-ERROR            VALUE 'E'.
               88  WS-ERR-FATAL            VALUE 'F'.
           05  WS-ERROR-CODE               PIC 9(04) VALUE ZERO.
           05  WS-ERROR-TEXT               PIC X(80) VALUE SPACES.

       01  WS-PROGRAM-INFO.
           05  WS-PROGRAM-NAME             PIC X(08) VALUE SPACES.
           05  WS-PROGRAM-VERSION          PIC X(05) VALUE SPACES.
           05  WS-PROGRAM-DATE             PIC X(08) VALUE SPACES.
           05  WS-BATCH-ID                 PIC X(10) VALUE SPACES.
           05  WS-RUN-DATE.
               10  WS-RUN-YEAR             PIC 9(04).
               10  WS-RUN-MONTH            PIC 9(02).
               10  WS-RUN-DAY              PIC 9(02).
           05  WS-RUN-TIME.
               10  WS-RUN-HOUR             PIC 9(02).
               10  WS-RUN-MINUTE           PIC 9(02).
               10  WS-RUN-SECOND           PIC 9(02).

       01  WS-WORK-FIELDS.
           05  WS-WORK-AMOUNT              PIC S9(11)V99 COMP-3.
           05  WS-WORK-COUNTER             PIC 9(09) COMP.
           05  WS-WORK-INDEX               PIC 9(05) COMP.
           05  WS-WORK-SUBSCRIPT           PIC 9(05) COMP.
           05  WS-WORK-DATE                PIC 9(08).
           05  WS-WORK-TIME                PIC 9(06).
           05  WS-WORK-FIELD-30            PIC X(30) VALUE SPACES.
           05  WS-WORK-FIELD-50            PIC X(50) VALUE SPACES.
           05  WS-WORK-FIELD-100           PIC X(100) VALUE SPACES.
