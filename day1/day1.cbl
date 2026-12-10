000100 IDENTIFICATION DIVISION.
000200 PROGRAM-ID.  AOC-DAY-1-1.
000300 AUTHOR.      MARA EBSKSJK.
000400 ENVIRONMENT DIVISION.
000410 INPUT-OUTPUT SECTION.
000420 FILE-CONTROL.
000430 SELECT PUZZLE-IN 
       ASSIGN TO "PUZZLE.1.1.TXT"
       ORGANIZATION IS LINE SEQUENTIAL.
000500 DATA DIVISION.
000510 FILE SECTION.
000520 FD PUZZLE-IN.
000570 01 INPUT-RECORD PIC AAA.
000600 WORKING-STORAGE SECTION.
000610 01 EOF PIC 9 VALUE 0.
000640 01 ARRAY-CNT PIC 9999 VALUE 2000.
000641 01 LINE-CNT PIC 9999.
000640 01 ARRAY-ITR PIC 9999 VALUE 0.
       01 CURR-VAL PIC 99 VALUE 0.
000642 01 CONVERSION.
000643   03 NUMBER-AS-STRING PIC XXX.
000644   03 NUMBER-NUMBER REDEFINES NUMBER-AS-STRING PIC 9(3).
       01 NUMBER-CNT.
           03 MAX-CNT  PIC 99 VALUE 0. 
           03 MAX-NR   PIC 999 VALUE 0.
           03 2ND-CNT  PIC 99 VALUE 0.
           03 2ND-NR   PIC 999 VALUE 0.
           03 3RD-CNT  PIC 99 VALUE 0.
           03 3RD-NR   PIC 999 VALUE 0.
       01 LOWEST-CNT.
           03 MIN-CNT  PIC 99 VALUE 99. 
           03 MIN-NR   PIC 999 VALUE 0.
           03 2-LAST-CNT  PIC 99 VALUE 99.
           03 2-LAST-NR   PIC 999 VALUE 0.
           03 3-LAST-CNT  PIC 99 VALUE 99.
           03 3-LAST-NR   PIC 999 VALUE 0.
       01 RESULT PIC 9(20).
000650 01 COUNTARRAY.
000660   03 ARRAY-CELL PIC 99 OCCURS 1 TO 9999 TIMES
                              DEPENDING ON ARRAY-CNT
                              VALUE 0.
000700 PROCEDURE DIVISION.
000710     OPEN INPUT PUZZLE-IN.
000800*    ACCEPT ARRAY-CNT.
000900*    DISPLAY "Array: " COUNTARRAY.
000910*    MOVE 1 TO ARRAY-ITR.
000920*    PERFORM UNTIL ARRAY-ITR > ARRAY-CNT
000921*        okay, also ist es das, wo ich das occurs ranschreibe
000922*        wo ich auch den index ran bastele
000930*        DISPLAY ARRAY-ITR " : " ARRAY-CELL(ARRAY-ITR)
000931*        WICHTIG: ERHÖH DEN ITERATOR DU BASTARD
000932*        ADD 1 TO ARRAY-ITR
000940*    END-PERFORM.
000950     PERFORM UNTIL EOF = 'Y'
000960      READ PUZZLE-IN INTO INPUT-RECORD
            AT END MOVE 'Y' TO EOF
            NOT AT END
               DISPLAY INPUT-RECORD
               ADD 1 TO LINE-CNT
      *        ADD 1 TO ARRAY-CNT
               MOVE INPUT-RECORD TO NUMBER-AS-STRING
               DISPLAY NUMBER-AS-STRING " AS INT: " NUMBER-NUMBER
               ADD 1 TO ARRAY-CELL(NUMBER-NUMBER)
      * DO MAGIC HERE
            END-READ
           END-PERFORM
           CLOSE PUZZLE-IN.

000990     DISPLAY "LINE-CNT: " LINE-CNT.
      *    DISPLAY "ARRAY: " COUNTARRAY.
           MOVE 1 TO ARRAY-ITR.
000920     PERFORM UNTIL ARRAY-ITR > ARRAY-CNT
000921*        okay, also ist es das, wo ich das occurs ranschreibe
000922*        wo ich auch den index ran bastele
               MOVE ARRAY-CELL(ARRAY-ITR) TO CURR-VAL
               if NOT (ARRAY-CELL(ARRAY-ITR) = 0)
      *           DISPLAY ARRAY-ITR " : " ARRAY-CELL(ARRAY-ITR)
                  IF ((CURR-VAL > MAX-CNT) OR (CURR-VAL = MAX-CNT))
                   DISPLAY "NEW MAX NR " ARRAY-ITR " (" 
                   ARRAY-CELL(ARRAY-ITR) ")"
                   DISPLAY "DEMOTE " MAX-NR " AND " 2ND-NR
                   MOVE 2ND-NR TO 3RD-NR
                   MOVE 2ND-CNT TO 3RD-CNT
                   MOVE MAX-NR TO 2ND-NR
                   MOVE MAX-CNT TO 2ND-CNT
                   MOVE ARRAY-CELL(ARRAY-ITR) TO MAX-CNT
                   MOVE ARRAY-ITR TO MAX-NR
                   
                  ELSE
                   IF ((CURR-VAL > 2ND-CNT) OR (CURR-VAL = 2ND-CNT))
                       DISPLAY "NEW 2ND NR " ARRAY-ITR " ("
                       ARRAY-CELL(ARRAY-ITR) ")"
                       DISPLAY "DEMOTE " 2ND-NR
                       MOVE 2ND-NR TO 3RD-NR
                       MOVE 2ND-CNT TO 3RD-CNT
                       MOVE ARRAY-CELL(ARRAY-ITR) TO 2ND-CNT
                       MOVE ARRAY-ITR TO 2ND-NR
                       
                   ELSE
                    IF ((CURR-VAL > 3RD-CNT) OR (CURR-VAL = 3RD-CNT))
                       MOVE ARRAY-CELL(ARRAY-ITR) TO 3RD-CNT
                       MOVE ARRAY-ITR TO 3RD-NR
                       DISPLAY "NEW 3RD-NR" ARRAY-ITR " ("
                       ARRAY-CELL(ARRAY-ITR) ")"
                    END-IF
                   END-IF
                  END-IF
               end-if
000930         
000931*        WICHTIG: ERHÖH DEN ITERATOR DU BASTARD
000932        ADD 1 TO ARRAY-ITR
000940     END-PERFORM.
           
           DISPLAY "LOWEST NUMBERS".

           MOVE 1 TO ARRAY-ITR.
           PERFORM UNTIL ARRAY-ITR > ARRAY-CNT
      *        okay, also ist es das, wo ich das occurs ranschreibe
      *        wo ich auch den index ran bastele
               MOVE ARRAY-CELL(ARRAY-ITR) TO CURR-VAL
               if NOT (ARRAY-CELL(ARRAY-ITR) = 0)
      *          DISPLAY ARRAY-ITR " : " ARRAY-CELL(ARRAY-ITR)
                  IF ((CURR-VAL < MIN-CNT) OR (CURR-VAL = MIN-CNT))
                   DISPLAY "NEW MIN NR " ARRAY-ITR " (" 
                   ARRAY-CELL(ARRAY-ITR) ")"
                   DISPLAY "PROMOTE " MIN-NR " AND " 2-LAST-NR
                   MOVE 2-LAST-NR TO 3-LAST-NR
                   MOVE 2-LAST-CNT TO 3-LAST-CNT
                   MOVE MIN-NR TO 2-LAST-NR
                   MOVE MIN-CNT TO 2-LAST-CNT
                   MOVE ARRAY-CELL(ARRAY-ITR) TO MIN-CNT
                   MOVE ARRAY-ITR TO MIN-NR
                   
                  ELSE
                   IF ((CURR-VAL < 2-LAST-CNT) OR 
                       (CURR-VAL = 2-LAST-CNT))
                       DISPLAY "NEW 2ND NR " ARRAY-ITR " ("
                       ARRAY-CELL(ARRAY-ITR) ")"
                       DISPLAY "PROMOTE " 2-LAST-NR
                       MOVE 2-LAST-NR TO 3-LAST-NR
                       MOVE 2-LAST-CNT TO 3-LAST-CNT
                       MOVE ARRAY-CELL(ARRAY-ITR) TO 2-LAST-CNT
                       MOVE ARRAY-ITR TO 2-LAST-NR
                       
                   ELSE
                    IF ((CURR-VAL < 3-LAST-CNT) OR 
                    (CURR-VAL = 3-LAST-CNT))
                       MOVE ARRAY-CELL(ARRAY-ITR) TO 3-LAST-CNT
                       MOVE ARRAY-ITR TO 3-LAST-NR
                       DISPLAY "NEW 3RD-NR" ARRAY-ITR " ("
                       ARRAY-CELL(ARRAY-ITR) ")"
                    END-IF
                   END-IF
                  END-IF
               end-if
         
      *        WICHTIG: ERHÖH DEN ITERATOR DU BASTARD
               ADD 1 TO ARRAY-ITR
            END-PERFORM.

           DISPLAY "MAX: " MAX-NR " (" MAX-CNT " )".
           DISPLAY "2ND: " 2ND-NR " (" 2ND-CNT " )".
           DISPLAY "3RD: " 3RD-NR " (" 3RD-CNT " )".
           COMPUTE RESULT = MAX-NR * 2ND-NR * 3RD-NR.
           DISPLAY "RESULT: " RESULT.

           DISPLAY "MIN: " MIN-NR " (" MIN-CNT " )".
           DISPLAY "2-L: " 2-LAST-NR " (" 2-LAST-CNT " )".
           DISPLAY "3-L: " 3-LAST-NR " (" 3-LAST-CNT " )".
           COMPUTE RESULT = MIN-NR * 2-LAST-NR * 3-LAST-NR.
           DISPLAY "RESULT: " RESULT.
001000     STOP RUN.     
