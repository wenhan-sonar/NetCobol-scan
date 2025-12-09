       IDENTIFICATION DIVISION.
       PROGRAM-ID. FILEUTIL.
      ******************************************************************
      * PROGRAM NAME: FILEUTIL                                         *
      * DESCRIPTION:  FILE UTILITY AND MAINTENANCE PROGRAM             *
      *               PROVIDES FILE BACKUP, RESTORE, AND MAINTENANCE   *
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
           SELECT SOURCE-FILE
               ASSIGN TO DYNAM-SOURCE-FILE-NAME
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS SOURCE-KEY
               FILE STATUS IS WS-SOURCE-STATUS.
           
           SELECT TARGET-FILE
               ASSIGN TO DYNAM-TARGET-FILE-NAME
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS TARGET-KEY
               FILE STATUS IS WS-TARGET-STATUS.
           
           SELECT BACKUP-FILE
               ASSIGN TO DYNAM-BACKUP-FILE-NAME
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-BACKUP-STATUS.
           
           SELECT RESTORE-FILE
               ASSIGN TO DYNAM-RESTORE-FILE-NAME
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-RESTORE-STATUS.
           
           SELECT CONTROL-CARD-FILE
               ASSIGN TO "CTLCARDS"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-CONTROL-STATUS.
           
           SELECT ACTIVITY-LOG
               ASSIGN TO "ACTLOG"
               ORGANIZATION IS SEQUENTIAL
               ACCESS MODE IS SEQUENTIAL
               FILE STATUS IS WS-LOG-STATUS.
       
       DATA DIVISION.
       FILE SECTION.
       
       FD  SOURCE-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 1000 CHARACTERS.
       01  SOURCE-RECORD.
           05  SOURCE-KEY                  PIC X(20).
           05  SOURCE-DATA                 PIC X(980).
       
       FD  TARGET-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 1000 CHARACTERS.
       01  TARGET-RECORD.
           05  TARGET-KEY                  PIC X(20).
           05  TARGET-DATA                 PIC X(980).
       
       FD  BACKUP-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 1020 CHARACTERS.
       01  BACKUP-RECORD.
           05  BACKUP-SEQ-NUM              PIC 9(10).
           05  BACKUP-TIMESTAMP            PIC X(14).
           05  BACKUP-DATA-RECORD          PIC X(1000).
       
       FD  RESTORE-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 1020 CHARACTERS.
       01  RESTORE-RECORD.
           05  RESTORE-SEQ-NUM             PIC 9(10).
           05  RESTORE-TIMESTAMP           PIC X(14).
           05  RESTORE-DATA-RECORD         PIC X(1000).
       
       FD  CONTROL-CARD-FILE
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 80 CHARACTERS.
       01  CONTROL-CARD-RECORD.
           05  CC-FUNCTION                 PIC X(10).
               88  CC-BACKUP               VALUE 'BACKUP'.
               88  CC-RESTORE              VALUE 'RESTORE'.
               88  CC-COPY                 VALUE 'COPY'.
               88  CC-VERIFY               VALUE 'VERIFY'.
               88  CC-REORGANIZE           VALUE 'REORGANIZE'.
               88  CC-COMPRESS             VALUE 'COMPRESS'.
               88  CC-INDEX-BUILD          VALUE 'REINDEX'.
               88  CC-PURGE                VALUE 'PURGE'.
           05  CC-SOURCE-FILE-NAME         PIC X(20).
           05  CC-TARGET-FILE-NAME         PIC X(20).
           05  CC-BACKUP-FILE-NAME         PIC X(20).
           05  FILLER                      PIC X(10).
       
       FD  ACTIVITY-LOG
           LABEL RECORDS ARE STANDARD
           RECORD CONTAINS 200 CHARACTERS.
       01  ACTIVITY-LOG-RECORD.
           05  LOG-TIMESTAMP               PIC X(14).
           05  LOG-FUNCTION                PIC X(10).
           05  LOG-FILE-NAME               PIC X(20).
           05  LOG-RECORD-COUNT            PIC 9(10).
           05  LOG-STATUS                  PIC X(10).
           05  LOG-MESSAGE                 PIC X(130).
           05  FILLER                      PIC X(06).
       
       WORKING-STORAGE SECTION.
       
       COPY COMMON-VARS.
       
       01  WS-FILE-STATUS-FIELDS.
           05  WS-SOURCE-STATUS            PIC X(02) VALUE SPACES.
           05  WS-TARGET-STATUS            PIC X(02) VALUE SPACES.
           05  WS-BACKUP-STATUS            PIC X(02) VALUE SPACES.
           05  WS-RESTORE-STATUS           PIC X(02) VALUE SPACES.
           05  WS-CONTROL-STATUS           PIC X(02) VALUE SPACES.
           05  WS-LOG-STATUS               PIC X(02) VALUE SPACES.
       
       01  WS-DYNAMIC-FILE-NAMES.
           05  DYNAM-SOURCE-FILE-NAME      PIC X(20) VALUE SPACES.
           05  DYNAM-TARGET-FILE-NAME      PIC X(20) VALUE SPACES.
           05  DYNAM-BACKUP-FILE-NAME      PIC X(20) VALUE SPACES.
           05  DYNAM-RESTORE-FILE-NAME     PIC X(20) VALUE SPACES.
       
       01  WS-OPERATION-COUNTERS.
           05  WS-RECORDS-READ             PIC 9(10) COMP VALUE ZERO.
           05  WS-RECORDS-WRITTEN          PIC 9(10) COMP VALUE ZERO.
           05  WS-RECORDS-UPDATED          PIC 9(10) COMP VALUE ZERO.
           05  WS-RECORDS-DELETED          PIC 9(10) COMP VALUE ZERO.
           05  WS-RECORDS-VERIFIED         PIC 9(10) COMP VALUE ZERO.
           05  WS-ERRORS-ENCOUNTERED       PIC 9(07) COMP VALUE ZERO.
           05  WS-WARNINGS-COUNT           PIC 9(07) COMP VALUE ZERO.
       
       01  WS-BACKUP-CONTROL.
           05  WS-BACKUP-SEQUENCE          PIC 9(10) COMP VALUE ZERO.
           05  WS-BACKUP-START-TIME.
               10  WS-BACKUP-START-YR      PIC 9(04).
               10  WS-BACKUP-START-MO      PIC 9(02).
               10  WS-BACKUP-START-DY      PIC 9(02).
               10  WS-BACKUP-START-HR      PIC 9(02).
               10  WS-BACKUP-START-MI      PIC 9(02).
               10  WS-BACKUP-START-SE      PIC 9(02).
           05  WS-BACKUP-END-TIME.
               10  WS-BACKUP-END-YR        PIC 9(04).
               10  WS-BACKUP-END-MO        PIC 9(02).
               10  WS-BACKUP-END-DY        PIC 9(02).
               10  WS-BACKUP-END-HR        PIC 9(02).
               10  WS-BACKUP-END-MI        PIC 9(02).
               10  WS-BACKUP-END-SE        PIC 9(02).
       
       01  WS-REORGANIZE-WORK.
           05  WS-REORG-NEW-FILE-NAME      PIC X(20).
           05  WS-REORG-OLD-FILE-NAME      PIC X(20).
           05  WS-REORG-TEMP-FILE-NAME     PIC X(20) VALUE 'REORGTEMP'.
           05  WS-REORG-RECORDS-MOVED      PIC 9(10) COMP VALUE ZERO.
           05  WS-REORG-SPACE-RECLAIMED    PIC 9(13) COMP VALUE ZERO.
       
       01  WS-COMPRESSION-WORK.
           05  WS-ORIGINAL-SIZE            PIC 9(13) COMP VALUE ZERO.
           05  WS-COMPRESSED-SIZE          PIC 9(13) COMP VALUE ZERO.
           05  WS-COMPRESSION-RATIO        PIC 9(03)V99 VALUE ZERO.
           05  WS-SPACE-SAVED              PIC 9(13) COMP VALUE ZERO.
       
       01  WS-INDEX-WORK.
           05  WS-INDEX-ENTRIES            PIC 9(10) COMP VALUE ZERO.
           05  WS-INDEX-LEVELS             PIC 9(02) VALUE ZERO.
           05  WS-INDEX-BUILD-TIME         PIC 9(07) VALUE ZERO.
       
       01  WS-VERIFY-WORK.
           05  WS-VERIFY-MISMATCHES        PIC 9(07) COMP VALUE ZERO.
           05  WS-VERIFY-MATCHES           PIC 9(10) COMP VALUE ZERO.
           05  WS-SOURCE-CHECKSUM          PIC 9(15) VALUE ZERO.
           05  WS-TARGET-CHECKSUM          PIC 9(15) VALUE ZERO.
       
       01  WS-PURGE-WORK.
           05  WS-PURGE-CUTOFF-DATE.
               10  WS-PURGE-YEAR           PIC 9(04).
               10  WS-PURGE-MONTH          PIC 9(02).
               10  WS-PURGE-DAY            PIC 9(02).
           05  WS-PURGE-DAYS-OLD           PIC 9(05) VALUE 90.
           05  WS-PURGE-RECORDS-DELETED    PIC 9(10) COMP VALUE ZERO.
       
       01  WS-CONSTANTS.
           05  WS-PROGRAM-ID               PIC X(08) VALUE 'FILEUTIL'.
           05  WS-VERSION                  PIC X(05) VALUE '1.0.0'.
           05  WS-MAX-FILE-SIZE            PIC 9(13) VALUE 9999999999999.
           05  WS-BUFFER-SIZE              PIC 9(07) VALUE 1000.
       
       01  WS-MESSAGES.
           05  WS-MSG-BACKUP-START         PIC X(50) VALUE
               'BACKUP OPERATION STARTED'.
           05  WS-MSG-BACKUP-COMPLETE      PIC X(50) VALUE
               'BACKUP OPERATION COMPLETED SUCCESSFULLY'.
           05  WS-MSG-RESTORE-START        PIC X(50) VALUE
               'RESTORE OPERATION STARTED'.
           05  WS-MSG-RESTORE-COMPLETE     PIC X(50) VALUE
               'RESTORE OPERATION COMPLETED SUCCESSFULLY'.
           05  WS-MSG-COPY-START           PIC X(50) VALUE
               'FILE COPY OPERATION STARTED'.
           05  WS-MSG-COPY-COMPLETE        PIC X(50) VALUE
               'FILE COPY COMPLETED SUCCESSFULLY'.
           05  WS-MSG-VERIFY-START         PIC X(50) VALUE
               'FILE VERIFICATION STARTED'.
           05  WS-MSG-VERIFY-COMPLETE      PIC X(50) VALUE
               'FILE VERIFICATION COMPLETED'.
           05  WS-MSG-REORG-START          PIC X(50) VALUE
               'FILE REORGANIZATION STARTED'.
           05  WS-MSG-REORG-COMPLETE       PIC X(50) VALUE
               'FILE REORGANIZATION COMPLETED'.
       
       PROCEDURE DIVISION.
       
      ******************************************************************
      * MAIN PROCESSING SECTION                                        *
      ******************************************************************
       0000-MAIN-PROCESS.
           PERFORM 1000-INITIALIZATION
           PERFORM 2000-PROCESS-CONTROL-CARDS
               UNTIL WS-EOF
           PERFORM 3000-FINALIZATION
           STOP RUN.
       
      ******************************************************************
      * INITIALIZATION SECTION                                         *
      ******************************************************************
       1000-INITIALIZATION.
           INITIALIZE WS-COMMON-FLAGS
                      WS-COMMON-COUNTERS
                      WS-OPERATION-COUNTERS
                      WS-BACKUP-CONTROL
                      WS-REORGANIZE-WORK
                      WS-COMPRESSION-WORK
                      WS-INDEX-WORK
                      WS-VERIFY-WORK
                      WS-PURGE-WORK
           
           MOVE 'FILEUTIL' TO WS-PROGRAM-NAME
           MOVE '1.0.0' TO WS-PROGRAM-VERSION
           ACCEPT WS-CURRENT-DATE-TIME FROM DATE YYYYMMDD
           ACCEPT WS-CURRENT-TIME FROM TIME
           
           PERFORM 1100-OPEN-CONTROL-AND-LOG
           PERFORM 1200-WRITE-LOG-START
           .
       
       1100-OPEN-CONTROL-AND-LOG.
           OPEN INPUT CONTROL-CARD-FILE
           IF WS-CONTROL-STATUS NOT = '00'
               DISPLAY 'ERROR OPENING CONTROL CARD FILE: '
                       WS-CONTROL-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           OPEN EXTEND ACTIVITY-LOG
           IF WS-LOG-STATUS NOT = '00' AND WS-LOG-STATUS NOT = '35'
               DISPLAY 'ERROR OPENING ACTIVITY LOG: ' WS-LOG-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           
           IF WS-LOG-STATUS = '35'
               CLOSE ACTIVITY-LOG
               OPEN OUTPUT ACTIVITY-LOG
               CLOSE ACTIVITY-LOG
               OPEN EXTEND ACTIVITY-LOG
           END-IF
           .
       
       1200-WRITE-LOG-START.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'START' TO LOG-FUNCTION
           MOVE SPACES TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'SUCCESS' TO LOG-STATUS
           MOVE 'FILE UTILITY PROGRAM STARTED' TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
      ******************************************************************
      * CONTROL CARD PROCESSING                                        *
      ******************************************************************
       2000-PROCESS-CONTROL-CARDS.
           PERFORM 2100-READ-CONTROL-CARD
           IF NOT WS-EOF
               PERFORM 2200-VALIDATE-CONTROL-CARD
               IF WS-VALID-DATA
                   PERFORM 2300-EXECUTE-FUNCTION
               ELSE
                   ADD 1 TO WS-ERRORS-ENCOUNTERED
                   PERFORM 2900-WRITE-ERROR-LOG
               END-IF
           END-IF
           .
       
       2100-READ-CONTROL-CARD.
           READ CONTROL-CARD-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2200-VALIDATE-CONTROL-CARD.
           SET WS-VALID-DATA TO TRUE
           
           IF NOT CC-BACKUP AND NOT CC-RESTORE AND
              NOT CC-COPY AND NOT CC-VERIFY AND
              NOT CC-REORGANIZE AND NOT CC-COMPRESS AND
              NOT CC-INDEX-BUILD AND NOT CC-PURGE
               SET WS-INVALID-DATA TO TRUE
               MOVE 'INVALID FUNCTION CODE' TO WS-ERROR-TEXT
           END-IF
           
           IF CC-SOURCE-FILE-NAME = SPACES AND
              (CC-BACKUP OR CC-COPY OR CC-VERIFY OR
               CC-REORGANIZE OR CC-PURGE)
               SET WS-INVALID-DATA TO TRUE
               MOVE 'SOURCE FILE NAME REQUIRED' TO WS-ERROR-TEXT
           END-IF
           
           IF CC-TARGET-FILE-NAME = SPACES AND
              (CC-COPY OR CC-RESTORE)
               SET WS-INVALID-DATA TO TRUE
               MOVE 'TARGET FILE NAME REQUIRED' TO WS-ERROR-TEXT
           END-IF
           .
       
       2300-EXECUTE-FUNCTION.
           INITIALIZE WS-OPERATION-COUNTERS
           
           EVALUATE TRUE
               WHEN CC-BACKUP
                   PERFORM 2310-EXECUTE-BACKUP
               WHEN CC-RESTORE
                   PERFORM 2320-EXECUTE-RESTORE
               WHEN CC-COPY
                   PERFORM 2330-EXECUTE-COPY
               WHEN CC-VERIFY
                   PERFORM 2340-EXECUTE-VERIFY
               WHEN CC-REORGANIZE
                   PERFORM 2350-EXECUTE-REORGANIZE
               WHEN CC-COMPRESS
                   PERFORM 2360-EXECUTE-COMPRESS
               WHEN CC-INDEX-BUILD
                   PERFORM 2370-EXECUTE-INDEX-BUILD
               WHEN CC-PURGE
                   PERFORM 2380-EXECUTE-PURGE
           END-EVALUATE
           .
       
       2310-EXECUTE-BACKUP.
           MOVE CC-SOURCE-FILE-NAME TO DYNAM-SOURCE-FILE-NAME
           MOVE CC-BACKUP-FILE-NAME TO DYNAM-BACKUP-FILE-NAME
           
           PERFORM 2311-OPEN-BACKUP-FILES
           PERFORM 2312-WRITE-LOG-BACKUP-START
           
           ACCEPT WS-BACKUP-START-TIME FROM DATE YYYYMMDD
           MOVE ZERO TO WS-BACKUP-SEQUENCE
           
           PERFORM 2313-READ-SOURCE-RECORD
           PERFORM 2314-BACKUP-RECORDS
               UNTIL WS-EOF
           
           ACCEPT WS-BACKUP-END-TIME FROM DATE YYYYMMDD
           
           PERFORM 2315-CLOSE-BACKUP-FILES
           PERFORM 2316-WRITE-LOG-BACKUP-COMPLETE
           .
       
       2311-OPEN-BACKUP-FILES.
           OPEN INPUT SOURCE-FILE
           IF WS-SOURCE-STATUS NOT = '00'
               MOVE 'ERROR OPENING SOURCE FILE FOR BACKUP' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
               GO TO 2311-EXIT
           END-IF
           
           OPEN OUTPUT BACKUP-FILE
           IF WS-BACKUP-STATUS NOT = '00'
               MOVE 'ERROR OPENING BACKUP FILE' TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
       2311-EXIT.
           EXIT.
       
       2312-WRITE-LOG-BACKUP-START.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'BACKUP' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'STARTED' TO LOG-STATUS
           MOVE WS-MSG-BACKUP-START TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
       2313-READ-SOURCE-RECORD.
           READ SOURCE-FILE NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2314-BACKUP-RECORDS.
           ADD 1 TO WS-BACKUP-SEQUENCE
           ADD 1 TO WS-RECORDS-READ
           
           MOVE WS-BACKUP-SEQUENCE TO BACKUP-SEQ-NUM
           MOVE WS-CURRENT-DATE-TIME TO BACKUP-TIMESTAMP
           MOVE SOURCE-RECORD TO BACKUP-DATA-RECORD
           
           WRITE BACKUP-RECORD
           IF WS-BACKUP-STATUS = '00'
               ADD 1 TO WS-RECORDS-WRITTEN
           ELSE
               MOVE 'ERROR WRITING BACKUP RECORD' TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
           
           PERFORM 2313-READ-SOURCE-RECORD
           .
       
       2315-CLOSE-BACKUP-FILES.
           CLOSE SOURCE-FILE BACKUP-FILE
           SET WS-NOT-EOF TO TRUE
           .
       
       2316-WRITE-LOG-BACKUP-COMPLETE.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'BACKUP' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE WS-RECORDS-WRITTEN TO LOG-RECORD-COUNT
           MOVE 'COMPLETED' TO LOG-STATUS
           MOVE WS-MSG-BACKUP-COMPLETE TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           
           DISPLAY 'BACKUP COMPLETED: ' WS-RECORDS-WRITTEN ' RECORDS'
           .
       
       2320-EXECUTE-RESTORE.
           MOVE CC-BACKUP-FILE-NAME TO DYNAM-RESTORE-FILE-NAME
           MOVE CC-TARGET-FILE-NAME TO DYNAM-TARGET-FILE-NAME
           
           PERFORM 2321-OPEN-RESTORE-FILES
           PERFORM 2322-WRITE-LOG-RESTORE-START
           
           PERFORM 2323-READ-RESTORE-RECORD
           PERFORM 2324-RESTORE-RECORDS
               UNTIL WS-EOF
           
           PERFORM 2325-CLOSE-RESTORE-FILES
           PERFORM 2326-WRITE-LOG-RESTORE-COMPLETE
           .
       
       2321-OPEN-RESTORE-FILES.
           OPEN INPUT RESTORE-FILE
           IF WS-RESTORE-STATUS NOT = '00'
               MOVE 'ERROR OPENING RESTORE FILE' TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
               GO TO 2321-EXIT
           END-IF
           
           OPEN OUTPUT TARGET-FILE
           IF WS-TARGET-STATUS NOT = '00'
               MOVE 'ERROR OPENING TARGET FILE FOR RESTORE' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
       2321-EXIT.
           EXIT.
       
       2322-WRITE-LOG-RESTORE-START.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'RESTORE' TO LOG-FUNCTION
           MOVE CC-TARGET-FILE-NAME TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'STARTED' TO LOG-STATUS
           MOVE WS-MSG-RESTORE-START TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
       2323-READ-RESTORE-RECORD.
           READ RESTORE-FILE
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2324-RESTORE-RECORDS.
           ADD 1 TO WS-RECORDS-READ
           
           MOVE RESTORE-DATA-RECORD TO TARGET-RECORD
           
           WRITE TARGET-RECORD
           IF WS-TARGET-STATUS = '00'
               ADD 1 TO WS-RECORDS-WRITTEN
           ELSE
               MOVE 'ERROR WRITING RESTORED RECORD' TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
           
           PERFORM 2323-READ-RESTORE-RECORD
           .
       
       2325-CLOSE-RESTORE-FILES.
           CLOSE RESTORE-FILE TARGET-FILE
           SET WS-NOT-EOF TO TRUE
           .
       
       2326-WRITE-LOG-RESTORE-COMPLETE.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'RESTORE' TO LOG-FUNCTION
           MOVE CC-TARGET-FILE-NAME TO LOG-FILE-NAME
           MOVE WS-RECORDS-WRITTEN TO LOG-RECORD-COUNT
           MOVE 'COMPLETED' TO LOG-STATUS
           MOVE WS-MSG-RESTORE-COMPLETE TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           
           DISPLAY 'RESTORE COMPLETED: ' WS-RECORDS-WRITTEN ' RECORDS'
           .
       
       2330-EXECUTE-COPY.
           MOVE CC-SOURCE-FILE-NAME TO DYNAM-SOURCE-FILE-NAME
           MOVE CC-TARGET-FILE-NAME TO DYNAM-TARGET-FILE-NAME
           
           PERFORM 2331-OPEN-COPY-FILES
           PERFORM 2332-WRITE-LOG-COPY-START
           
           PERFORM 2333-READ-SOURCE-RECORD-COPY
           PERFORM 2334-COPY-RECORDS
               UNTIL WS-EOF
           
           PERFORM 2335-CLOSE-COPY-FILES
           PERFORM 2336-WRITE-LOG-COPY-COMPLETE
           .
       
       2331-OPEN-COPY-FILES.
           OPEN INPUT SOURCE-FILE
           IF WS-SOURCE-STATUS NOT = '00'
               MOVE 'ERROR OPENING SOURCE FILE FOR COPY' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
               GO TO 2331-EXIT
           END-IF
           
           OPEN OUTPUT TARGET-FILE
           IF WS-TARGET-STATUS NOT = '00'
               MOVE 'ERROR OPENING TARGET FILE FOR COPY' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
       2331-EXIT.
           EXIT.
       
       2332-WRITE-LOG-COPY-START.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'COPY' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'STARTED' TO LOG-STATUS
           MOVE WS-MSG-COPY-START TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
       2333-READ-SOURCE-RECORD-COPY.
           READ SOURCE-FILE NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2334-COPY-RECORDS.
           ADD 1 TO WS-RECORDS-READ
           
           MOVE SOURCE-RECORD TO TARGET-RECORD
           
           WRITE TARGET-RECORD
           IF WS-TARGET-STATUS = '00'
               ADD 1 TO WS-RECORDS-WRITTEN
           ELSE
               MOVE 'ERROR WRITING COPIED RECORD' TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
           
           PERFORM 2333-READ-SOURCE-RECORD-COPY
           .
       
       2335-CLOSE-COPY-FILES.
           CLOSE SOURCE-FILE TARGET-FILE
           SET WS-NOT-EOF TO TRUE
           .
       
       2336-WRITE-LOG-COPY-COMPLETE.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'COPY' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE WS-RECORDS-WRITTEN TO LOG-RECORD-COUNT
           MOVE 'COMPLETED' TO LOG-STATUS
           MOVE WS-MSG-COPY-COMPLETE TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           
           DISPLAY 'FILE COPY COMPLETED: ' WS-RECORDS-WRITTEN 
                   ' RECORDS'
           .
       
       2340-EXECUTE-VERIFY.
           MOVE CC-SOURCE-FILE-NAME TO DYNAM-SOURCE-FILE-NAME
           MOVE CC-TARGET-FILE-NAME TO DYNAM-TARGET-FILE-NAME
           
           PERFORM 2341-OPEN-VERIFY-FILES
           PERFORM 2342-WRITE-LOG-VERIFY-START
           
           MOVE ZERO TO WS-SOURCE-CHECKSUM
           MOVE ZERO TO WS-TARGET-CHECKSUM
           
           PERFORM 2343-VERIFY-FILES
           
           PERFORM 2345-CLOSE-VERIFY-FILES
           PERFORM 2346-WRITE-LOG-VERIFY-COMPLETE
           .
       
       2341-OPEN-VERIFY-FILES.
           OPEN INPUT SOURCE-FILE
           IF WS-SOURCE-STATUS NOT = '00'
               MOVE 'ERROR OPENING SOURCE FILE FOR VERIFY' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
               GO TO 2341-EXIT
           END-IF
           
           OPEN INPUT TARGET-FILE
           IF WS-TARGET-STATUS NOT = '00'
               MOVE 'ERROR OPENING TARGET FILE FOR VERIFY' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
       2341-EXIT.
           EXIT.
       
       2342-WRITE-LOG-VERIFY-START.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'VERIFY' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'STARTED' TO LOG-STATUS
           MOVE WS-MSG-VERIFY-START TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
       2343-VERIFY-FILES.
           READ SOURCE-FILE NEXT
               AT END
                   SET WS-EOF TO TRUE
               NOT AT END
                   ADD 1 TO WS-RECORDS-READ
                   PERFORM 2344-VERIFY-SINGLE-RECORD
           END-READ
           
           IF NOT WS-EOF
               PERFORM 2343-VERIFY-FILES
           END-IF
           .
       
       2344-VERIFY-SINGLE-RECORD.
           MOVE SOURCE-KEY TO TARGET-KEY
           READ TARGET-FILE
               INVALID KEY
                   ADD 1 TO WS-VERIFY-MISMATCHES
                   MOVE 'RECORD NOT FOUND IN TARGET FILE' 
                       TO WS-ERROR-TEXT
                   PERFORM 2900-WRITE-ERROR-LOG
               NOT INVALID KEY
                   IF SOURCE-RECORD = TARGET-RECORD
                       ADD 1 TO WS-VERIFY-MATCHES
                       ADD 1 TO WS-RECORDS-VERIFIED
                   ELSE
                       ADD 1 TO WS-VERIFY-MISMATCHES
                       MOVE 'RECORD CONTENT MISMATCH' TO WS-ERROR-TEXT
                       PERFORM 2900-WRITE-ERROR-LOG
                   END-IF
           END-READ
           .
       
       2345-CLOSE-VERIFY-FILES.
           CLOSE SOURCE-FILE TARGET-FILE
           SET WS-NOT-EOF TO TRUE
           .
       
       2346-WRITE-LOG-VERIFY-COMPLETE.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'VERIFY' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE WS-RECORDS-VERIFIED TO LOG-RECORD-COUNT
           MOVE 'COMPLETED' TO LOG-STATUS
           MOVE WS-MSG-VERIFY-COMPLETE TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           
           DISPLAY 'VERIFICATION COMPLETED'
           DISPLAY 'RECORDS MATCHED    : ' WS-VERIFY-MATCHES
           DISPLAY 'RECORDS MISMATCHED : ' WS-VERIFY-MISMATCHES
           .
       
       2350-EXECUTE-REORGANIZE.
           MOVE CC-SOURCE-FILE-NAME TO WS-REORG-OLD-FILE-NAME
           MOVE WS-REORG-OLD-FILE-NAME TO DYNAM-SOURCE-FILE-NAME
           MOVE WS-REORG-TEMP-FILE-NAME TO DYNAM-TARGET-FILE-NAME
           
           PERFORM 2351-OPEN-REORG-FILES
           PERFORM 2352-WRITE-LOG-REORG-START
           
           PERFORM 2353-READ-SOURCE-RECORD-REORG
           PERFORM 2354-REORG-RECORDS
               UNTIL WS-EOF
           
           PERFORM 2355-CLOSE-REORG-FILES
           PERFORM 2356-REPLACE-OLD-WITH-NEW
           PERFORM 2357-WRITE-LOG-REORG-COMPLETE
           .
       
       2351-OPEN-REORG-FILES.
           OPEN INPUT SOURCE-FILE
           IF WS-SOURCE-STATUS NOT = '00'
               MOVE 'ERROR OPENING SOURCE FILE FOR REORGANIZE' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
               GO TO 2351-EXIT
           END-IF
           
           OPEN OUTPUT TARGET-FILE
           IF WS-TARGET-STATUS NOT = '00'
               MOVE 'ERROR OPENING TEMP FILE FOR REORGANIZE' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
       2351-EXIT.
           EXIT.
       
       2352-WRITE-LOG-REORG-START.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'REORGANIZE' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'STARTED' TO LOG-STATUS
           MOVE WS-MSG-REORG-START TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
       2353-READ-SOURCE-RECORD-REORG.
           READ SOURCE-FILE NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2354-REORG-RECORDS.
           ADD 1 TO WS-RECORDS-READ
           
           MOVE SOURCE-RECORD TO TARGET-RECORD
           
           WRITE TARGET-RECORD
           IF WS-TARGET-STATUS = '00'
               ADD 1 TO WS-RECORDS-WRITTEN
               ADD 1 TO WS-REORG-RECORDS-MOVED
           ELSE
               MOVE 'ERROR WRITING REORGANIZED RECORD' 
                   TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
           
           PERFORM 2353-READ-SOURCE-RECORD-REORG
           .
       
       2355-CLOSE-REORG-FILES.
           CLOSE SOURCE-FILE TARGET-FILE
           SET WS-NOT-EOF TO TRUE
           .
       
       2356-REPLACE-OLD-WITH-NEW.
           DISPLAY 'REORGANIZATION PHASE COMPLETE'
           DISPLAY 'RECORDS MOVED: ' WS-REORG-RECORDS-MOVED
           .
       
       2357-WRITE-LOG-REORG-COMPLETE.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'REORGANIZE' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE WS-REORG-RECORDS-MOVED TO LOG-RECORD-COUNT
           MOVE 'COMPLETED' TO LOG-STATUS
           MOVE WS-MSG-REORG-COMPLETE TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
       2360-EXECUTE-COMPRESS.
           DISPLAY 'FILE COMPRESSION FUNCTION NOT YET IMPLEMENTED'
           MOVE 'COMPRESS NOT AVAILABLE' TO WS-ERROR-TEXT
           ADD 1 TO WS-WARNINGS-COUNT
           PERFORM 2900-WRITE-ERROR-LOG
           .
       
       2370-EXECUTE-INDEX-BUILD.
           DISPLAY 'INDEX REBUILD FUNCTION NOT YET IMPLEMENTED'
           MOVE 'INDEX BUILD NOT AVAILABLE' TO WS-ERROR-TEXT
           ADD 1 TO WS-WARNINGS-COUNT
           PERFORM 2900-WRITE-ERROR-LOG
           .
       
       2380-EXECUTE-PURGE.
           MOVE CC-SOURCE-FILE-NAME TO DYNAM-SOURCE-FILE-NAME
           
           PERFORM 2381-OPEN-PURGE-FILE
           PERFORM 2382-WRITE-LOG-PURGE-START
           PERFORM 2383-CALCULATE-PURGE-CUTOFF
           
           PERFORM 2384-READ-SOURCE-RECORD-PURGE
           PERFORM 2385-PURGE-RECORDS
               UNTIL WS-EOF
           
           PERFORM 2386-CLOSE-PURGE-FILE
           PERFORM 2387-WRITE-LOG-PURGE-COMPLETE
           .
       
       2381-OPEN-PURGE-FILE.
           OPEN I-O SOURCE-FILE
           IF WS-SOURCE-STATUS NOT = '00'
               MOVE 'ERROR OPENING FILE FOR PURGE' TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
           .
       
       2382-WRITE-LOG-PURGE-START.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'PURGE' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'STARTED' TO LOG-STATUS
           MOVE 'PURGE OPERATION STARTED' TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
       2383-CALCULATE-PURGE-CUTOFF.
           COMPUTE WS-PURGE-CUTOFF-DATE = 
               WS-CURRENT-DATE-TIME - WS-PURGE-DAYS-OLD
           .
       
       2384-READ-SOURCE-RECORD-PURGE.
           READ SOURCE-FILE NEXT
               AT END
                   SET WS-EOF TO TRUE
           END-READ
           .
       
       2385-PURGE-RECORDS.
           ADD 1 TO WS-RECORDS-READ
           
           DELETE SOURCE-FILE
           IF WS-SOURCE-STATUS = '00'
               ADD 1 TO WS-RECORDS-DELETED
               ADD 1 TO WS-PURGE-RECORDS-DELETED
           ELSE
               MOVE 'ERROR DELETING RECORD' TO WS-ERROR-TEXT
               ADD 1 TO WS-ERRORS-ENCOUNTERED
               PERFORM 2900-WRITE-ERROR-LOG
           END-IF
           
           PERFORM 2384-READ-SOURCE-RECORD-PURGE
           .
       
       2386-CLOSE-PURGE-FILE.
           CLOSE SOURCE-FILE
           SET WS-NOT-EOF TO TRUE
           .
       
       2387-WRITE-LOG-PURGE-COMPLETE.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'PURGE' TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE WS-PURGE-RECORDS-DELETED TO LOG-RECORD-COUNT
           MOVE 'COMPLETED' TO LOG-STATUS
           MOVE 'PURGE OPERATION COMPLETED' TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           
           DISPLAY 'PURGE COMPLETED: ' WS-PURGE-RECORDS-DELETED 
                   ' RECORDS DELETED'
           .
       
       2900-WRITE-ERROR-LOG.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE CC-FUNCTION TO LOG-FUNCTION
           MOVE CC-SOURCE-FILE-NAME TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'ERROR' TO LOG-STATUS
           MOVE WS-ERROR-TEXT TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
      ******************************************************************
      * FINALIZATION SECTION                                           *
      ******************************************************************
       3000-FINALIZATION.
           PERFORM 3100-WRITE-LOG-END
           PERFORM 3200-CLOSE-FILES
           PERFORM 3300-DISPLAY-SUMMARY
           .
       
       3100-WRITE-LOG-END.
           MOVE WS-CURRENT-DATE-TIME TO LOG-TIMESTAMP
           MOVE 'END' TO LOG-FUNCTION
           MOVE SPACES TO LOG-FILE-NAME
           MOVE ZERO TO LOG-RECORD-COUNT
           MOVE 'SUCCESS' TO LOG-STATUS
           MOVE 'FILE UTILITY PROGRAM ENDED' TO LOG-MESSAGE
           WRITE ACTIVITY-LOG-RECORD
           .
       
       3200-CLOSE-FILES.
           CLOSE CONTROL-CARD-FILE ACTIVITY-LOG
           .
       
       3300-DISPLAY-SUMMARY.
           DISPLAY '*** FILE UTILITY PROCESSING COMPLETE ***'
           DISPLAY 'RECORDS READ      : ' WS-RECORDS-READ
           DISPLAY 'RECORDS WRITTEN   : ' WS-RECORDS-WRITTEN
           DISPLAY 'RECORDS VERIFIED  : ' WS-RECORDS-VERIFIED
           DISPLAY 'RECORDS DELETED   : ' WS-RECORDS-DELETED
           DISPLAY 'ERRORS ENCOUNTERED: ' WS-ERRORS-ENCOUNTERED
           DISPLAY 'WARNINGS          : ' WS-WARNINGS-COUNT
           
           IF WS-ERRORS-ENCOUNTERED > ZERO
               MOVE 8 TO RETURN-CODE
           ELSE IF WS-WARNINGS-COUNT > ZERO
               MOVE 4 TO RETURN-CODE
           ELSE
               MOVE 0 TO RETURN-CODE
           END-IF
           .
