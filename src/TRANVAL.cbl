       IDENTIFICATION DIVISION.
       PROGRAM-ID. TRANVAL.
       AUTHOR. Batch-Banking-Project.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ACCOUNT-MASTER ASSIGN TO "data/ACCTMAST.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS RANDOM
               RECORD KEY IS ACCT-NUMBER
               FILE STATUS IS WS-ACCTMAST-STATUS.

           SELECT TRAN-IN-FILE ASSIGN TO "data/transactions.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-TRANIN-STATUS.

           SELECT TRAN-VALID-FILE ASSIGN TO "data/valid_transactions.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-VALID-STATUS.

           SELECT TRAN-REJECT-FILE ASSIGN TO "data/rejected_transactions.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-REJECT-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  ACCOUNT-MASTER.
           COPY "ACCTREC.cpy".

       FD  TRAN-IN-FILE.
           COPY "TRANREC.cpy".

       FD  TRAN-VALID-FILE.
           COPY "TRANREC.cpy"
               REPLACING ==TRANSACTION-RECORD== BY ==VALID-TRAN-RECORD==
                         LEADING ==TRAN-== BY ==VT-==.

       FD  TRAN-REJECT-FILE.
           COPY "REJTRAN.cpy".

       WORKING-STORAGE SECTION.
       01  WS-ACCTMAST-STATUS        PIC XX.
       01  WS-TRANIN-STATUS          PIC XX.
       01  WS-VALID-STATUS           PIC XX.
       01  WS-REJECT-STATUS          PIC XX.

       01  WS-TRANIN-EOF             PIC X VALUE 'N'.
           88  TRANIN-EOF                VALUE 'Y'.

       01  WS-REJECT-CODE            PIC X(4).
       01  WS-REJECT-TEXT            PIC X(46).

       01  WS-COUNTERS.
           05  WS-TOTAL-READ         PIC 9(7) VALUE 0.
           05  WS-TOTAL-VALID        PIC 9(7) VALUE 0.
           05  WS-TOTAL-REJECTED     PIC 9(7) VALUE 0.

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM INITIALIZE-RUN
           PERFORM PROCESS-TRANSACTIONS
           PERFORM CLOSE-DOWN
           STOP RUN.

       INITIALIZE-RUN.
           DISPLAY " TRANVAL - Transaction Validation"
           OPEN INPUT ACCOUNT-MASTER
           OPEN INPUT TRAN-IN-FILE
           OPEN OUTPUT TRAN-VALID-FILE
           OPEN OUTPUT TRAN-REJECT-FILE
           IF WS-ACCTMAST-STATUS NOT = "00" OR WS-TRANIN-STATUS NOT = "00"
               DISPLAY "ERROR OPENING INPUT FILES: "
                       WS-ACCTMAST-STATUS " / " WS-TRANIN-STATUS
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF.

       PROCESS-TRANSACTIONS.
           PERFORM READ-TRAN-IN
           PERFORM UNTIL TRANIN-EOF
               ADD 1 TO WS-TOTAL-READ
               PERFORM VALIDATE-TRANSACTION
               PERFORM READ-TRAN-IN
           END-PERFORM.

       READ-TRAN-IN.
           READ TRAN-IN-FILE
               AT END
                   MOVE 'Y' TO WS-TRANIN-EOF
           END-READ.

       VALIDATE-TRANSACTION.
           MOVE SPACES TO WS-REJECT-CODE
           MOVE SPACES TO WS-REJECT-TEXT

           IF NOT (TRAN-DEPOSIT OR TRAN-WITHDRAWAL OR TRAN-TRANSFER)
               MOVE "TYPE" TO WS-REJECT-CODE
               MOVE "Invalid transaction type" TO WS-REJECT-TEXT
           END-IF

           IF WS-REJECT-CODE = SPACES AND TRAN-AMOUNT NOT > 0
               MOVE "AMT0" TO WS-REJECT-CODE
               MOVE "Transaction amount must be greater than zero"
                   TO WS-REJECT-TEXT
           END-IF

           IF WS-REJECT-CODE = SPACES
               PERFORM CHECK-FROM-ACCOUNT
           END-IF

           IF WS-REJECT-CODE = SPACES AND TRAN-TRANSFER
               PERFORM CHECK-TRANSFER-TARGET
           END-IF

           IF WS-REJECT-CODE = SPACES
               PERFORM WRITE-VALID-TRAN
           ELSE
               PERFORM WRITE-REJECTED-TRAN
           END-IF.

       CHECK-FROM-ACCOUNT.
           MOVE TRAN-FROM-ACCT TO ACCT-NUMBER
           READ ACCOUNT-MASTER
               INVALID KEY
                   MOVE "NOAC" TO WS-REJECT-CODE
                   MOVE "From account not found" TO WS-REJECT-TEXT
               NOT INVALID KEY
                   IF NOT ACCT-ACTIVE
                       MOVE "INAC" TO WS-REJECT-CODE
                       MOVE "From account is not active" TO WS-REJECT-TEXT
                   ELSE
                       IF (TRAN-WITHDRAWAL OR TRAN-TRANSFER)
                          AND ACCT-BALANCE < TRAN-AMOUNT
                           MOVE "NSF " TO WS-REJECT-CODE
                           MOVE "Insufficient funds" TO WS-REJECT-TEXT
                       END-IF
                   END-IF
           END-READ.

       CHECK-TRANSFER-TARGET.
           IF TRAN-TO-ACCT = TRAN-FROM-ACCT
               MOVE "SAME" TO WS-REJECT-CODE
               MOVE "From and to account are identical"
                   TO WS-REJECT-TEXT
           ELSE
               MOVE TRAN-TO-ACCT TO ACCT-NUMBER
               READ ACCOUNT-MASTER
                   INVALID KEY
                       MOVE "NOAC" TO WS-REJECT-CODE
                       MOVE "To account not found" TO WS-REJECT-TEXT
                   NOT INVALID KEY
                       IF NOT ACCT-ACTIVE
                           MOVE "INAC" TO WS-REJECT-CODE
                           MOVE "To account is not active"
                               TO WS-REJECT-TEXT
                       END-IF
               END-READ
           END-IF.

       WRITE-VALID-TRAN.
           WRITE VALID-TRAN-RECORD FROM TRANSACTION-RECORD
           ADD 1 TO WS-TOTAL-VALID.

       WRITE-REJECTED-TRAN.
           MOVE TRAN-ID          TO REJ-TRAN-ID
           MOVE TRAN-DATE        TO REJ-TRAN-DATE
           MOVE TRAN-TYPE        TO REJ-TRAN-TYPE
           MOVE TRAN-FROM-ACCT   TO REJ-FROM-ACCT
           MOVE TRAN-TO-ACCT     TO REJ-TO-ACCT
           MOVE TRAN-AMOUNT      TO REJ-AMOUNT
           MOVE TRAN-DESC        TO REJ-DESC
           MOVE WS-REJECT-CODE   TO REJ-REASON-CODE
           MOVE WS-REJECT-TEXT   TO REJ-REASON-TEXT
           WRITE REJECT-RECORD
           ADD 1 TO WS-TOTAL-REJECTED.

       CLOSE-DOWN.
           CLOSE ACCOUNT-MASTER
           CLOSE TRAN-IN-FILE
           CLOSE TRAN-VALID-FILE
           CLOSE TRAN-REJECT-FILE
           DISPLAY "Transactions read    : " WS-TOTAL-READ
           DISPLAY "Transactions valid   : " WS-TOTAL-VALID
           DISPLAY "Transactions rejected: " WS-TOTAL-REJECTED
