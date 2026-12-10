000100 IDENTIFICATION DIVISION.
000200     PROGRAM-ID.  AOC-DAY-2.
000300     AUTHOR.      MARA EBSKSJK.
000400 ENVIRONMENT DIVISION.
000410     INPUT-OUTPUT SECTION.
000420     FILE-CONTROL.
000430     SELECT PUZZLE-IN 
           ASSIGN TO "PUZZLE-INPUT.TXT".
000500 DATA DIVISION.
000510     FILE SECTION.
000520     FD PUZZLE-IN.
000570       01 INPUT-RECORD PIC A.
000600     WORKING-STORAGE SECTION.
           01 EOF           PIC 9    VALUE 0.
           01 WORLD-LEN     PIC 9    VALUE 6.
           01 WORLD-POS     PIC 9    VALUE 1.
           01 TOTAL-STEPS   PIC 9999 VALUE 0.
000650     01 WORLD         PIC A(6) VALUE "roygbv".
           01 TEST-PROG     PIC A(5) VALUE "obbvb".                     DONT FORGET TO CHANGE LENGTH
           01 PROG-LEN      PIC 9999 VALUE 0.
           01 PROG-POS      PIC 9999 VALUE 1.
           01 GET-NEXT      PIC 9    VALUE 0.                           INDICATES TO GET THE NEXT INSTRUCTION

           01 LOGIC.
             03 CURR-STEPS  PIC 9    VALUE 0.                           CURRENT STEPS TAKEN FOR THE SEARCH
             03 CURR-INS    PIC A           .                           CURRENT INSTRUCTION OF PROGRAM
             03 CURR-CHAR   PIC A           .                           CURRENT CHAR OF WORLD
             03 CURR-IND    PIC 9    VALUE 1.                           CURRENT INDEX
             03 ITERATIONS  PIC 99   VALUE 0.                           how many iterations?

           01 COUNTER.
             03 COUNTER-R.
                05 R-VALUE PIC 9     VALUE 1.
                05 R-COUNT PIC 999   VALUE 0.
             03 COUNTER-O.
                05 O-VALUE PIC 9     VALUE 2.
                05 O-COUNT PIC 999   VALUE 0.
             03 COUNTER-Y.
                05 Y-VALUE PIC 9     VALUE 3.
                05 Y-COUNT PIC 999   VALUE 0.
             03 COUNTER-G.
                05 G-VALUE PIC 9     VALUE 4.
                05 G-COUNT PIC 999   VALUE 0.
             03 COUNTER-B.
                05 B-VALUE PIC 9     VALUE 5.
                05 B-COUNT PIC 999   VALUE 0.
             03 COUNTER-V.
                05 V-VALUE PIC 9     VALUE 6.
                05 V-COUNT PIC 999   VALUE 0.

           01 COUNT-LOGIC.
             03 IDEAL-STEPS    PIC 9999 VALUE 0.
             03 IDEAL-RESULT   PIC S99  VALUE 0.
             03 IDEAL-ADDITION PIC 9    VALUE 6.
             03 CURRENT-VAL    PIC 9    VALUE 1.
000700 PROCEDURE DIVISION.
000710     OPEN INPUT PUZZLE-IN.
      
      *    GET PROGRAM LEN
           INSPECT TEST-PROG TALLYING PROG-LEN FOR ALL CHARACTERS.

           DISPLAY "LEN: " PROG-LEN.

           DISPLAY "WORLD: " WORLD.

           DISPLAY "PROG: " TEST-PROG.
           
           MOVE WORLD(CURR-IND:1) TO CURR-CHAR
           PERFORM UNTIL EOF > 0
             READ PUZZLE-IN RECORD INTO INPUT-RECORD
                AT END 
                   MOVE 1 TO EOF
                   EXIT PERFORM
             END-READ
             DISPLAY "GOT INPUT: " INPUT-RECORD " @ INS: " PROG-POS
             MOVE INPUT-RECORD TO CURR-INS
      *      COUNT EVERY GOTTEN INPUT FOR FURTHER USE
             
             MOVE 0 TO GET-NEXT
             PERFORM UNTIL GET-NEXT > 0
      *      MOVE TEST-PROG(PROG-POS:1) TO CURR-INS
             EVALUATE CURR-INS
                WHEN "r"
                   ADD 1 TO R-COUNT
                WHEN "o"
                   ADD 1 TO O-COUNT
                WHEN "y"
                   ADD 1 TO Y-COUNT
                WHEN "g"
                   ADD 1 TO G-COUNT
                WHEN "b"
                   ADD 1 TO B-COUNT
                WHEN "v"
                   ADD 1 TO V-COUNT
             END-EVALUATE
             PERFORM UNTIL CURR-INS = CURR-CHAR
      
                ADD 1 TO CURR-STEPS
                ADD 1 TO CURR-IND
                ADD 1 TO ITERATIONS
      *         RESET INDEX IF IT IS OVER THE END
                IF CURR-IND = 7
                   MOVE 1 TO CURR-IND
                END-IF
      *         DISPLAY "OLD CHAR: " CURR-CHAR
                MOVE WORLD(CURR-IND:1) TO CURR-CHAR
      *         DISPLAY "NEW INDEX: " CURR-IND " NEW CHAR: " CURR-CHAR
                
             END-PERFORM
      *      DISPLAY "ITERATED " ITERATIONS " TIMES" 
             IF ITERATIONS = 0
                ADD 1 TO CURR-IND
                IF CURR-IND = 7
                   MOVE 1 TO CURR-IND
                END-IF
                MOVE WORLD(CURR-IND:1) TO CURR-CHAR
                ADD 1 TO CURR-STEPS
      *        DISPLAY "SKIPPED LOOP. NEW IND: " CURR-IND " NEW CHAR "
      *        CURR-CHAR " NEW STEPS " CURR-STEPS
             ELSE
                MOVE 0 TO ITERATIONS
                ADD 1 TO PROG-POS
               DISPLAY CURR-STEPS " TAKEN TO REACH " CURR-INS
                ADD CURR-STEPS TO TOTAL-STEPS
                MOVE 0 TO CURR-STEPS
                MOVE 1 TO GET-NEXT
             END-IF
             END-PERFORM
           END-PERFORM

           DISPLAY "EXECUTED " PROG-POS " INSTRUCTIONS"
             
           DISPLAY "STEPS FOR PROGRAMM: " TOTAl-STEPS.
           CLOSE PUZZLE-IN.

           DISPLAY "PROGRAM DATA"
           DISPLAY "R: " R-COUNT
           DISPLAY "O: " O-COUNT
           DISPLAY "Y: " Y-COUNT
           DISPLAY "G: " G-COUNT
           DISPLAY "B: " B-COUNT
           DISPLAY "V: " V-COUNT

           IF R-COUNT > 0
             COMPUTE IDEAL-RESULT = R-VALUE - CURRENT-VAL 
             
             IF IDEAL-RESULT < 1
                ADD 6 TO IDEAL-RESULT
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " R-VALUE
                ADD IDEAL-RESULT TO IDEAL-STEPS
             ELSE
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " R-VALUE
             END-IF

            PERFORM UNTIL R-COUNT < 3
      *      WHILE WERE MOVING FROM R TO R IT TAKES ALWAYS 6 STEPS
             ADD 6 TO IDEAL-STEPS
             SUBTRACT 1 FROM R-COUNT
            END-PERFORM
            MOVE R-VALUE TO CURRENT-VAL
           END-IF

           IF V-COUNT > 0
             COMPUTE IDEAL-RESULT = V-VALUE - CURRENT-VAL 
             
             IF IDEAL-RESULT < 1
                ADD 6 TO IDEAL-RESULT
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " V-VALUE
             ELSE
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " V-VALUE
             END-IF

            PERFORM UNTIL V-COUNT < 3
      *      WHILE WERE MOVING FROM V TO V IT TAKES ALWAYS 6 STEPS
             ADD 6 TO IDEAL-STEPS
             SUBTRACT 1 FROM V-COUNT
            END-PERFORM
            MOVE V-VALUE TO CURRENT-VAL
           END-IF

           IF B-COUNT > 0
             COMPUTE IDEAL-RESULT = B-VALUE - CURRENT-VAL 
             
             IF IDEAL-RESULT < 1
                ADD 6 TO IDEAL-RESULT
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " B-VALUE
             ELSE
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " B-VALUE
             END-IF

            PERFORM UNTIL B-COUNT < 3
      *      WHILE WERE MOVING FROM V TO V IT TAKES ALWAYS 6 STEPS
             ADD 6 TO IDEAL-STEPS
             DISPLAY "6 FROM " B-COUNT " TO " B-COUNT " : " IDEAL-STEPS
             SUBTRACT 1 FROM B-COUNT
            END-PERFORM
            MOVE B-VALUE TO CURRENT-VAL
           END-IF

           IF G-COUNT > 0
             COMPUTE IDEAL-RESULT = G-VALUE - CURRENT-VAL 
             
             IF IDEAL-RESULT < 1
                ADD 6 TO IDEAL-RESULT
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " G-VALUE
             ELSE
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " G-VALUE
             END-IF

            PERFORM UNTIL G-COUNT < 3
      *      WHILE WERE MOVING FROM G TO G IT TAKES ALWAYS 6 STEPS
             ADD 6 TO IDEAL-STEPS
             SUBTRACT 1 FROM G-COUNT
            END-PERFORM
            MOVE G-VALUE TO CURRENT-VAL
           END-IF

           IF Y-COUNT > 0
             COMPUTE IDEAL-RESULT = Y-VALUE - CURRENT-VAL 
             IF IDEAL-RESULT < 1
                ADD 6 TO IDEAL-RESULT
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " Y-VALUE
             ELSE
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " Y-VALUE
             END-IF

            PERFORM UNTIL Y-COUNT < 3
      *      WHILE WERE MOVING FROM Y TO Y IT TAKES ALWAYS 6 STEPS
             ADD 6 TO IDEAL-STEPS
             SUBTRACT 1 FROM Y-COUNT
            END-PERFORM
            MOVE Y-VALUE TO CURRENT-VAL
           END-IF

           IF O-COUNT > 0
             COMPUTE IDEAL-RESULT = O-VALUE - CURRENT-VAL 
             
             IF IDEAL-RESULT < 1
                ADD 6 TO IDEAL-RESULT
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " O-VALUE
             ELSE
                ADD IDEAL-RESULT TO IDEAL-STEPS
                DISPLAY IDEAL-RESULT " FROM " CURRENT-VAL " TO " O-VALUE
             END-IF

            PERFORM UNTIL O-COUNT < 3
      *      WHILE WERE MOVING FROM O TO O IT TAKES ALWAYS 6 STEPS
             ADD 6 TO IDEAL-STEPS
             SUBTRACT 1 FROM O-COUNT
            END-PERFORM
            MOVE O-VALUE TO CURRENT-VAL
           END-IF
          
           DISPLAY "IDEAL STEPS: " IDEAL-STEPS

001000     STOP RUN.     
