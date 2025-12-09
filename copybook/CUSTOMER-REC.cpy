      ******************************************************************
      * CUSTOMER RECORD COPYBOOK                                       *
      * DESCRIPTION: CUSTOMER MASTER FILE RECORD LAYOUT                *
      * DATE CREATED: 2025-12-09                                       *
      ******************************************************************
       01  CUSTOMER-RECORD.
           05  CUST-KEY-INFO.
               10  CUST-ID                 PIC 9(10).
               10  CUST-BRANCH-CODE        PIC X(04).
           05  CUST-PERSONAL-INFO.
               10  CUST-LAST-NAME          PIC X(30).
               10  CUST-FIRST-NAME         PIC X(30).
               10  CUST-MIDDLE-NAME        PIC X(30).
               10  CUST-BIRTH-DATE.
                   15  CUST-BIRTH-YEAR     PIC 9(04).
                   15  CUST-BIRTH-MONTH    PIC 9(02).
                   15  CUST-BIRTH-DAY      PIC 9(02).
               10  CUST-GENDER             PIC X(01).
                   88  CUST-MALE           VALUE 'M'.
                   88  CUST-FEMALE         VALUE 'F'.
                   88  CUST-OTHER          VALUE 'O'.
               10  CUST-SSN                PIC 9(09).
           05  CUST-CONTACT-INFO.
               10  CUST-ADDRESS-LINE1      PIC X(50).
               10  CUST-ADDRESS-LINE2      PIC X(50).
               10  CUST-CITY               PIC X(30).
               10  CUST-STATE              PIC X(02).
               10  CUST-ZIP-CODE           PIC X(10).
               10  CUST-COUNTRY            PIC X(03).
               10  CUST-PHONE-HOME         PIC X(15).
               10  CUST-PHONE-MOBILE       PIC X(15).
               10  CUST-PHONE-WORK         PIC X(15).
               10  CUST-EMAIL              PIC X(60).
           05  CUST-ACCOUNT-INFO.
               10  CUST-STATUS             PIC X(01).
                   88  CUST-ACTIVE         VALUE 'A'.
                   88  CUST-INACTIVE       VALUE 'I'.
                   88  CUST-SUSPENDED      VALUE 'S'.
                   88  CUST-CLOSED         VALUE 'C'.
               10  CUST-OPEN-DATE.
                   15  CUST-OPEN-YEAR      PIC 9(04).
                   15  CUST-OPEN-MONTH     PIC 9(02).
                   15  CUST-OPEN-DAY       PIC 9(02).
               10  CUST-CLOSE-DATE.
                   15  CUST-CLOSE-YEAR     PIC 9(04).
                   15  CUST-CLOSE-MONTH    PIC 9(02).
                   15  CUST-CLOSE-DAY      PIC 9(02).
               10  CUST-RATING             PIC X(01).
                   88  CUST-EXCELLENT      VALUE 'A'.
                   88  CUST-GOOD           VALUE 'B'.
                   88  CUST-FAIR           VALUE 'C'.
                   88  CUST-POOR           VALUE 'D'.
               10  CUST-CREDIT-LIMIT       PIC 9(09)V99 COMP-3.
               10  CUST-BALANCE            PIC S9(09)V99 COMP-3.
               10  CUST-YTD-PURCHASES      PIC 9(11)V99 COMP-3.
               10  CUST-LTD-PURCHASES      PIC 9(13)V99 COMP-3.
           05  CUST-PREFERENCES.
               10  CUST-PREFERRED-CONTACT  PIC X(01).
                   88  PREFER-EMAIL        VALUE 'E'.
                   88  PREFER-PHONE        VALUE 'P'.
                   88  PREFER-MAIL         VALUE 'M'.
               10  CUST-MARKETING-FLAG     PIC X(01).
                   88  MARKETING-ALLOWED   VALUE 'Y'.
                   88  MARKETING-DENIED    VALUE 'N'.
               10  CUST-NEWSLETTER-FLAG    PIC X(01).
                   88  NEWSLETTER-YES      VALUE 'Y'.
                   88  NEWSLETTER-NO       VALUE 'N'.
               10  CUST-LANGUAGE           PIC X(02).
           05  CUST-AUDIT-INFO.
               10  CUST-CREATE-DATE.
                   15  CUST-CREATE-YEAR    PIC 9(04).
                   15  CUST-CREATE-MONTH   PIC 9(02).
                   15  CUST-CREATE-DAY     PIC 9(02).
               10  CUST-CREATE-TIME.
                   15  CUST-CREATE-HOUR    PIC 9(02).
                   15  CUST-CREATE-MIN     PIC 9(02).
                   15  CUST-CREATE-SEC     PIC 9(02).
               10  CUST-CREATE-USER        PIC X(08).
               10  CUST-UPDATE-DATE.
                   15  CUST-UPDATE-YEAR    PIC 9(04).
                   15  CUST-UPDATE-MONTH   PIC 9(02).
                   15  CUST-UPDATE-DAY     PIC 9(02).
               10  CUST-UPDATE-TIME.
                   15  CUST-UPDATE-HOUR    PIC 9(02).
                   15  CUST-UPDATE-MIN     PIC 9(02).
                   15  CUST-UPDATE-SEC     PIC 9(02).
               10  CUST-UPDATE-USER        PIC X(08).
               10  CUST-UPDATE-COUNT       PIC 9(05).
           05  CUST-FILLER                 PIC X(50).
