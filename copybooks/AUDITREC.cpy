       01  AUDIT-RECORD.
           05  AUD-RUN-DATE         PIC 9(8).
           05  AUD-TRAN-ID          PIC 9(10).
           05  AUD-TRAN-TYPE        PIC X(2).
           05  AUD-ACCT-NUMBER      PIC 9(9).
           05  AUD-AMOUNT           PIC 9(9)V99.
           05  AUD-BAL-BEFORE       PIC S9(11)V99.
           05  AUD-BAL-AFTER        PIC S9(11)V99.
           05  AUD-ACTION           PIC X(10).