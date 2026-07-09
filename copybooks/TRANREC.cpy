       01  TRANSACTION-RECORD.
           05  TRAN-ID              PIC 9(10).
           05  TRAN-DATE            PIC 9(8).
           05  TRAN-TYPE            PIC X(2).
               88  TRAN-DEPOSIT         VALUE 'DP'.
               88  TRAN-WITHDRAWAL      VALUE 'WD'.
               88  TRAN-TRANSFER        VALUE 'TR'.
           05  TRAN-FROM-ACCT       PIC 9(9).
           05  TRAN-TO-ACCT         PIC 9(9).
           05  TRAN-AMOUNT          PIC 9(9)V99.
           05  TRAN-DESC            PIC X(20).