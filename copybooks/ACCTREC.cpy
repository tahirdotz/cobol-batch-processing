01  ACCOUNT-RECORD.
           05  ACCT-NUMBER          PIC 9(9).
           05  ACCT-NAME            PIC X(30).
           05  ACCT-TYPE            PIC X(1).
               88  ACCT-SAVINGS         VALUE 'S'.
               88  ACCT-CHECKING        VALUE 'C'.
           05  ACCT-STATUS          PIC X(1).
               88  ACCT-ACTIVE          VALUE 'A'.
               88  ACCT-CLOSED          VALUE 'C'.
               88  ACCT-FROZEN          VALUE 'F'.
           05  ACCT-BALANCE         PIC S9(11)V99 COMP-3.
           05  ACCT-OPEN-DATE       PIC 9(8).
           05  ACCT-LAST-UPDATE     PIC 9(8).
           05  ACCT-TRAN-COUNT      PIC 9(5).