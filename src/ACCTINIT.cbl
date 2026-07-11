      IDENTIFICATION DIVISION.
       PROGRAM-ID. ACCTINIT.
       AUTHOR. Batch-Banking-Project.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SEED-FILE ASSIGN TO "data/accounts_seed.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-SEED-STATUS.

           SELECT ACCOUNT-MASTER ASSIGN TO "data/ACCTMAST.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS ACCT-NUMBER
               FILE STATUS IS WS-ACCTMAST-STATUS.

    DATA DIVISION.
       FILE SECTION.
       FD  SEED-FILE.
       01  SEED-RECORD.
           05  SEED-ACCT-NUMBER     PIC 9(9).
           05  SEED-ACCT-NAME       PIC X(30).
           05  SEED-ACCT-TYPE       PIC X(1).
           05  SEED-ACCT-STATUS     PIC X(1).
           05  SEED-ACCT-BALANCE    PIC 9(11)V99.
           05  SEED-ACCT-OPEN-DATE  PIC 9(8).

       FD  ACCOUNT-MASTER.
           COPY "ACCTREC.cpy".

       WORKING-STORAGE SECTION.
       01  WS-SEED-STATUS            PIC XX.
       01  WS-ACCTMAST-STATUS        PIC XX.
       01  WS-SEED-EOF               PIC X VALUE 'N'.
           88  SEED-EOF                  VALUE 'Y'.
       01  WS-ACCOUNTS-LOADED        PIC 9(5) VALUE 0.
       01  WS-ACCOUNTS-SKIPPED       PIC 9(5) VALUE 0.


      MAIN-LOGIC.
           PERFORM INITIALIZE-RUN
           PERFORM BUILD-MASTER
           PERFORM CLOSE-DOWN
           STOP RUN.

       INITIALIZE-RUN.
           DISPLAY " ACCTINIT - Account Master Load Utility"
           OPEN INPUT SEED-FILE
           IF WS-SEED-STATUS NOT = "00"
               DISPLAY "ERROR OPENING SEED FILE: " WS-SEED-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
           OPEN OUTPUT ACCOUNT-MASTER
           IF WS-ACCTMAST-STATUS NOT = "00"
               DISPLAY "ERROR OPENING ACCOUNT MASTER: " WS-ACCTMAST-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF.

       BUILD-MASTER.
           PERFORM READ-SEED
           PERFORM UNTIL SEED-EOF
               MOVE SEED-ACCT-NUMBER     TO ACCT-NUMBER
               MOVE SEED-ACCT-NAME       TO ACCT-NAME
               MOVE SEED-ACCT-TYPE       TO ACCT-TYPE
               MOVE SEED-ACCT-STATUS     TO ACCT-STATUS
               MOVE SEED-ACCT-BALANCE    TO ACCT-BALANCE
               MOVE SEED-ACCT-OPEN-DATE  TO ACCT-OPEN-DATE
               MOVE SEED-ACCT-OPEN-DATE  TO ACCT-LAST-UPDATE
               MOVE 0                    TO ACCT-TRAN-COUNT
               WRITE ACCOUNT-RECORD
                   INVALID KEY
                       ADD 1 TO WS-ACCOUNTS-SKIPPED
                       DISPLAY "DUPLICATE ACCOUNT SKIPPED: "
                               SEED-ACCT-NUMBER
                   NOT INVALID KEY
                       ADD 1 TO WS-ACCOUNTS-LOADED
               END-WRITE
               PERFORM READ-SEED
           END-PERFORM.

       READ-SEED.
           READ SEED-FILE
               AT END
                   MOVE 'Y' TO WS-SEED-EOF
           END-READ.

       CLOSE-DOWN.
           CLOSE SEED-FILE
           CLOSE ACCOUNT-MASTER
           DISPLAY "Accounts loaded : " WS-ACCOUNTS-LOADED
           DISPLAY "Accounts skipped: " WS-ACCOUNTS-SKIPPED
   