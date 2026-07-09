       01  REJECT-RECORD.
           05  REJ-TRAN-ID          PIC 9(10).
           05  REJ-TRAN-DATE        PIC 9(8).
           05  REJ-TRAN-TYPE        PIC X(2).
           05  REJ-FROM-ACCT        PIC 9(9).
           05  REJ-TO-ACCT          PIC 9(9).
           05  REJ-AMOUNT           PIC 9(9)V99.
           05  REJ-DESC             PIC X(20).
           05  REJ-REASON-CODE      PIC X(4).
           05  REJ-REASON-TEXT      PIC X(46).