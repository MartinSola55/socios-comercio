       IDENTIFICATION DIVISION.
       PROGRAM-ID. LISTASOC.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  OP PIC 9.
       01  LIN	PIC 99.
       PROCEDURE DIVISION.
       02 SECTION.
       10.
       20. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
           PERFORM VARYING LIN FROM 1 BY 1 UNTIL LIN > 23
                  DISPLAY ALL "±" SIZE 80 LINE LIN POSITION 1
           END-PERFORM.
           PERFORM VARYING LIN FROM 2 BY 1 UNTIL LIN > 22
                  DISPLAY ALL  "°" SIZE 78 LINE LIN POSITION 2
           END-PERFORM.
           PERFORM VARYING LIN FROM 9 BY 1 UNTIL LIN > 17
                  DISPLAY ALL  "²" SIZE 34 LINE LIN POSITION 23
           END-PERFORM.
           DISPLAY " CUERPO BOMBEROS VOLUNTARIOS SAN CARLOS " 
               LINE 02 POSITION 20
           DISPLAY " Socios Comerciales - Listados " LINE 04 
               POSITION 25
           DISPLAY "                                "
             LINE 10 POSITION 24 REVERSE  
           DISPLAY " 1) Num‚rico                    "
             LINE 11 POSITION 24 REVERSE                  
           DISPLAY "                                "
             LINE 12 POSITION 24 REVERSE  
           DISPLAY " 2) Alfab‚tico                  "
             LINE 13 POSITION 24 REVERSE
           DISPLAY "                                "
             LINE 14 POSITION 24 REVERSE  
           DISPLAY " 3) Men£ Anterior               "
             LINE 15 POSITION 24 REVERSE.
           DISPLAY "                                "
             LINE 16 POSITION 24 REVERSE  
           DISPLAY "                             " LINE 24 
                POSITION 01 REVERSE
           DISPLAY "  INGRESE OPCION:    " LINE 24 POSITION 28
                     REVERSE.
           DISPLAY "                                  " LINE 24 
               POSITION 47 REVERSE
           PERFORM RUT-ACEP  
           GO 30 40 50 
             DEPENDING OP.
       30. CALL "LISTSOCN"
           CANCEL "LISTSOCN"
           GO 60. 
       40. CALL "LISTSOCA"
           CANCEL "LISTSOCA"
           GO 60.
       50. EXIT PROGRAM.
       60. GO 20.

       RUT-ACEP SECTION.
       1A. 
       2A. ACCEPT OP LINE 24 POSITION 46 REVERSE PROMPT ECHO TAB
             NO BEEP. 
           IF OP < 1 OR > 3 GO 2A.
       3A. EXIT.