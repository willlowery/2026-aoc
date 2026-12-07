       IDENTIFICATION DIVISION.
       PROGRAM-ID. AC-Day-One.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
           FILE-CONTROL.
           SELECT INPUT-FILE ASSIGN TO "d01.txt"
           ORGANIZATION IS LINE SEQUENTIAL
           FILE STATUS IS WS-FILE-STATUS.

       DATA DIVISION.
       FILE SECTION.
           FD INPUT-FILE.
       01 INPUT-RECORD       PIC X(100).

       WORKING-STORAGE SECTION.
       01  WS-FILE-STATUS     PIC XX.
           88 WS-SUCCESS      VALUE '00'.
           88 WS-EOF          VALUE '10'.
       01  LINE-TRIMMED       PIC X(5).
       01  LINE-AS-NUMBER     PIC 9(3).
       01  RESULT             PIC 9(12).
       01  T-FREQ.
           05 T-FREQ-ROW OCCURS 999 TIMES.
               10 FREQ-INDEX PIC 9(3).
               10 FREQ-COUNT PIC 9(5) VALUE 0.
               10 FREQ-SET   PIC X(1) VALUE 'N'.


       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           OPEN INPUT INPUT-FILE
           IF NOT WS-SUCCESS
           DISPLAY "Unable to open File: " WS-FILE-STATUS
           STOP RUN
           END-IF

           PERFORM UNTIL WS-EOF
           READ INPUT-FILE
           AT END
           SET WS-EOF TO TRUE
           NOT AT END
           MOVE FUNCTION TRIM(INPUT-RECORD)
           TO LINE-TRIMMED;

           MOVE FUNCTION NUMVAL(LINE-TRIMMED)
           TO LINE-AS-NUMBER;

           MOVE 'Y'
           TO FREQ-SET(LINE-AS-NUMBER);

           MOVE LINE-AS-NUMBER
           TO FREQ-INDEX(LINE-AS-NUMBER);

           COMPUTE FREQ-COUNT(LINE-AS-NUMBER)
           = FREQ-COUNT(LINE-AS-NUMBER) + 1
           END-READ
           END-PERFORM

           CLOSE INPUT-FILE

           SORT T-FREQ-ROW ON DESCENDING KEY FREQ-COUNT

           COMPUTE RESULT =
           FREQ-INDEX(1) * FREQ-INDEX(2) * FREQ-INDEX(3)

           DISPLAY "PART ONE: " RESULT
           SORT T-FREQ-ROW
           ON DESCENDING KEY FREQ-SET
           ON ASCENDING KEY FREQ-COUNT
           ;

           COMPUTE RESULT =
           FREQ-INDEX(1) * FREQ-INDEX(2) * FREQ-INDEX(3);

           DISPLAY "PART TWO: " RESULT;

           STOP RUN.
