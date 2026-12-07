       IDENTIFICATION DIVISION.
       PROGRAM-ID. AC-DAY-THREE.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
           FILE-CONTROL.
           SELECT INPUT-FILE ASSIGN TO "d03.txt"
           ORGANIZATION IS LINE SEQUENTIAL
           FILE STATUS IS WS-FILE-STATUS.

       DATA DIVISION.
       FILE SECTION.
           FD INPUT-FILE.
       01 INPUT-RECORD PIC X(150).


       WORKING-STORAGE SECTION.
       01 WS-FILE-STATUS PIC XX.
           88 WS-SUCCESS  VALUE '00'.
           88 WS-EOF      VALUE '01'.
       01 INPUT-WIDTH      PIC 9(3) VALUE 141.
       01 INPUT-HEIGHT     PIC 9(3) VALUE 141.
       01 LOOP-COUNTER     PIC 9(3) VALUE 1.
       01 IS-SQUARE-X      PIC 9(3).
       01 IS-SQUARE-Y      PIC 9(3).
       01 IS-SQUARE-DIST   PIC 9(3).
       01 IS-SQUARE-RET    PIC X.
           88 IT-SQUARE     VALUE 'Y'.
           88 IT-NOT-SQUARE VALUE 'N'.
       01 PART-ONE-Y       PIC 9(3).
       01 PART-ONE-X       PIC 9(3).
       01 PART-ONE-DIST    PIC 9(3).
       01 PART-ONE-COUNT   PIC 9(10).
       01 T-INPUT-DATA.
           05 INPUT-ROW.
               10 INPUT-COLUMN PIC X(150) OCCURS 141.

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.

           OPEN INPUT INPUT-FILE
           IF NOT WS-SUCCESS
           DISPLAY "File No Open: " WS-FILE-STATUS
           STOP RUN
           END-IF

           PERFORM UNTIL WS-EOF
           READ INPUT-FILE
           AT END
           SET WS-EOF TO TRUE
           NOT AT END
           SET INPUT-COLUMN(LOOP-COUNTER) TO INPUT-RECORD
           COMPUTE LOOP-COUNTER = LOOP-COUNTER + 1
           END-READ
           END-PERFORM
           CLOSE INPUT-FILE

           SET INPUT-WIDTH TO
           FUNCTION LENGTH (FUNCTION TRIM(INPUT-COLUMN(1)))
           PERFORM PART-ONE

           STOP RUN.


      * CHECK IS-SQUARE FOR EACH x,y for all distances; 0 < distance 141.
      * IF TRUE COUNT UP.
       PART-ONE.
           SET PART-ONE-COUNT TO 0

           PERFORM VARYING PART-ONE-Y FROM 1 BY 1
           UNTIL PART-ONE-Y > INPUT-WIDTH
           PERFORM VARYING PART-ONE-X FROM 1 By 1
           UNTIL PART-ONE-X > INPUT-WIDTH
           PERFORM VARYING PART-ONE-DIST FROM 1 BY 1
           UNTIL PART-ONE-DIST > INPUT-WIDTH
           SET IS-SQUARE-Y TO PART-ONE-Y
           SET IS-SQUARE-X TO PART-ONE-X
           SET IS-SQUARE-DIST TO PART-ONE-DIST
           PERFORM IS-SQUARE
           IF IS-SQUARE-RET = 'Y'
           COMPUTE PART-ONE-COUNT = PART-ONE-COUNT + 1
           END-IF
           END-PERFORM
           END-PERFORM
           END-PERFORM
           DISPLAY PART-ONE-COUNT
           EXIT PARAGRAPH.


      * PARAMS: IS-SQAURE-X
      *       | IS-SQUARE-Y
      *       | IS-SQAURE-DIST
      *       | INPUT-COLUMN
      * RETURNS Y/N TO IS-SQUARE-RET
      * GIVEN An X, Y, DIST
      * CHECK X, Y              = #
      *       X + DIST, Y       = #
      *       X, Y + DIST       = #
      *       X + DIST Y + DIST = #

       IS-SQUARE.
           SET IS-SQUARE-RET TO 'N'
           IF (IS-SQUARE-X + IS-SQUARE-DIST) > INPUT-WIDTH
           EXIT PARAGRAPH
           END-IF
           IF (IS-SQUARE-Y + IS-SQUARE-DIST) > INPUT-WIDTH
           EXIT PARAGRAPH
           END-IF
           IF INPUT-COLUMN(IS-SQUARE-Y)(IS-SQUARE-X:1) = '.'
           EXIT PARAGRAPH
           END-IF
           IF INPUT-COLUMN(IS-SQUARE-Y + IS-SQUARE-DIST)
           (IS-SQUARE-X:1) = '.'
           EXIT PARAGRAPH
           END-IF
           IF INPUT-COLUMN(IS-SQUARE-Y)
           (IS-SQUARE-X+IS-SQUARE-DIST:1) = '.'
           EXIT PARAGRAPH
           END-IF
           IF INPUT-COLUMN(IS-SQUARE-Y + IS-SQUARE-DIST)
           (IS-SQUARE-X + IS-SQUARE-DIST:1) = '.'
           EXIT PARAGRAPH
           END-IF

           SET IS-SQUARE-RET TO 'Y'.
           EXIT PARAGRAPH.
