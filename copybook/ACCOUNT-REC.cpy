      ******************************************************************
      * ACCOUNT RECORD COPYBOOK                                        *
      * DESCRIPTION: BANKING ACCOUNT FILE RECORD LAYOUT                *
      * DATE CREATED: 2025-12-09                                       *
      ******************************************************************
       01  ACCOUNT-RECORD.
           05  ACCT-KEY-INFO.
               10  ACCT-NUMBER             PIC 9(12).
               10  ACCT-TYPE               PIC X(02).
                   88  ACCT-CHECKING       VALUE 'CK'.
                   88  ACCT-SAVINGS        VALUE 'SV'.
                   88  ACCT-MONEY-MARKET   VALUE 'MM'.
                   88  ACCT-CD             VALUE 'CD'.
                   88  ACCT-LOAN           VALUE 'LN'.
                   88  ACCT-CREDIT-CARD    VALUE 'CC'.
               10  ACCT-CUST-ID            PIC 9(10).
               10  ACCT-BRANCH-CODE        PIC X(04).
           05  ACCT-BALANCE-INFO.
               10  ACCT-CURRENT-BAL        PIC S9(11)V99 COMP-3.
               10  ACCT-AVAILABLE-BAL      PIC S9(11)V99 COMP-3.
               10  ACCT-PENDING-BAL        PIC S9(11)V99 COMP-3.
               10  ACCT-HOLD-AMOUNT        PIC 9(11)V99 COMP-3.
               10  ACCT-MIN-BAL            PIC 9(09)V99 COMP-3.
               10  ACCT-MAX-BAL            PIC 9(11)V99 COMP-3.
           05  ACCT-RATE-INFO.
               10  ACCT-INTEREST-RATE      PIC 9(02)V9(04) COMP-3.
               10  ACCT-PENALTY-RATE       PIC 9(02)V9(04) COMP-3.
               10  ACCT-BONUS-RATE         PIC 9(02)V9(04) COMP-3.
               10  ACCT-INTEREST-YTD       PIC 9(09)V99 COMP-3.
               10  ACCT-INTEREST-LTD       PIC 9(11)V99 COMP-3.
           05  ACCT-TRANSACTION-INFO.
               10  ACCT-LAST-TRAN-DATE.
                   15  ACCT-LAST-TRAN-YR   PIC 9(04).
                   15  ACCT-LAST-TRAN-MO   PIC 9(02).
                   15  ACCT-LAST-TRAN-DY   PIC 9(02).
               10  ACCT-LAST-TRAN-TYPE     PIC X(02).
               10  ACCT-LAST-TRAN-AMT      PIC S9(11)V99 COMP-3.
               10  ACCT-TRAN-COUNT-MTD     PIC 9(05).
               10  ACCT-TRAN-COUNT-YTD     PIC 9(07).
               10  ACCT-DEBIT-COUNT-MTD    PIC 9(05).
               10  ACCT-CREDIT-COUNT-MTD   PIC 9(05).
           05  ACCT-STATUS-INFO.
               10  ACCT-STATUS             PIC X(01).
                   88  ACCT-OPEN           VALUE 'O'.
                   88  ACCT-CLOSED         VALUE 'C'.
                   88  ACCT-FROZEN         VALUE 'F'.
                   88  ACCT-DORMANT        VALUE 'D'.
               10  ACCT-OPEN-DATE.
                   15  ACCT-OPEN-YEAR      PIC 9(04).
                   15  ACCT-OPEN-MONTH     PIC 9(02).
                   15  ACCT-OPEN-DAY       PIC 9(02).
               10  ACCT-CLOSE-DATE.
                   15  ACCT-CLOSE-YEAR     PIC 9(04).
                   15  ACCT-CLOSE-MONTH    PIC 9(02).
                   15  ACCT-CLOSE-DAY      PIC 9(02).
               10  ACCT-MATURITY-DATE.
                   15  ACCT-MAT-YEAR       PIC 9(04).
                   15  ACCT-MAT-MONTH      PIC 9(02).
                   15  ACCT-MAT-DAY        PIC 9(02).
           05  ACCT-FEE-INFO.
               10  ACCT-MONTHLY-FEE        PIC 9(05)V99 COMP-3.
               10  ACCT-OVERDRAFT-FEE      PIC 9(05)V99 COMP-3.
               10  ACCT-MAINT-FEE          PIC 9(05)V99 COMP-3.
               10  ACCT-FEES-YTD           PIC 9(07)V99 COMP-3.
               10  ACCT-FEES-LTD           PIC 9(09)V99 COMP-3.
           05  ACCT-OVERDRAFT-INFO.
               10  ACCT-OD-PROTECTION-FLAG PIC X(01).
                   88  OD-PROTECTION-YES   VALUE 'Y'.
                   88  OD-PROTECTION-NO    VALUE 'N'.
               10  ACCT-OD-LIMIT           PIC 9(07)V99 COMP-3.
               10  ACCT-OD-AMOUNT          PIC 9(07)V99 COMP-3.
               10  ACCT-OD-COUNT-MTD       PIC 9(03).
               10  ACCT-OD-COUNT-YTD       PIC 9(05).
           05  ACCT-LINKED-INFO.
               10  ACCT-LINKED-ACCT        PIC 9(12).
               10  ACCT-LINKED-TYPE        PIC X(02).
               10  ACCT-SWEEP-FLAG         PIC X(01).
                   88  SWEEP-ENABLED       VALUE 'Y'.
                   88  SWEEP-DISABLED      VALUE 'N'.
               10  ACCT-SWEEP-THRESHOLD    PIC 9(09)V99 COMP-3.
           05  ACCT-AUDIT-INFO.
               10  ACCT-CREATE-DATE.
                   15  ACCT-CREATE-YEAR    PIC 9(04).
                   15  ACCT-CREATE-MONTH   PIC 9(02).
                   15  ACCT-CREATE-DAY     PIC 9(02).
               10  ACCT-CREATE-TIME.
                   15  ACCT-CREATE-HOUR    PIC 9(02).
                   15  ACCT-CREATE-MIN     PIC 9(02).
                   15  ACCT-CREATE-SEC     PIC 9(02).
               10  ACCT-CREATE-USER        PIC X(08).
               10  ACCT-UPDATE-DATE.
                   15  ACCT-UPDATE-YEAR    PIC 9(04).
                   15  ACCT-UPDATE-MONTH   PIC 9(02).
                   15  ACCT-UPDATE-DAY     PIC 9(02).
               10  ACCT-UPDATE-TIME.
                   15  ACCT-UPDATE-HOUR    PIC 9(02).
                   15  ACCT-UPDATE-MIN     PIC 9(02).
                   15  ACCT-UPDATE-SEC     PIC 9(02).
               10  ACCT-UPDATE-USER        PIC X(08).
               10  ACCT-UPDATE-COUNT       PIC 9(07).
           05  ACCT-FILLER                 PIC X(40).
