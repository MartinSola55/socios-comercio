       IDENTIFICATION DIVISION.
       PROGRAM-ID. MENU1.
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
           PERFORM VARYING LIN FROM 7 BY 1 UNTIL LIN > 19
                  DISPLAY ALL  "²" SIZE 34 LINE LIN POSITION 23
           END-PERFORM.
           DISPLAY " CUERPO BOMBEROS VOLUNTARIOS SAN CARLOS " 
               LINE 02 POSITION 20
           DISPLAY " SOCIOS COMERCIALES " LINE 04 POSITION 30
           DISPLAY "                                "
             LINE 8 POSITION 24 REVERSE  
           DISPLAY " 1) Altas                       "
             LINE 9 POSITION 24 REVERSE                  
           DISPLAY "                                "
             LINE 10 POSITION 24 REVERSE  
           DISPLAY " 2) Bajas                       "
             LINE 11 POSITION 24 REVERSE
           DISPLAY "                                "
             LINE 12 POSITION 24 REVERSE  
           DISPLAY " 3) Modificaciones              "
             LINE 13 POSITION 24 REVERSE 
           DISPLAY "                                "
             LINE 14 POSITION 24 REVERSE  
           DISPLAY " 4) Listados                    "
             LINE 15 POSITION 24 REVERSE.
           DISPLAY "                                "
             LINE 16 POSITION 24 REVERSE  
           DISPLAY " 5) Men£ Principal              "
             LINE 17 POSITION 24 REVERSE.
           DISPLAY "                                "
             LINE 18 POSITION 24 REVERSE  
           DISPLAY "                             " LINE 24 
                POSITION 01 REVERSE
           DISPLAY "  INGRESE OPCION:    " LINE 24 POSITION 28
                     REVERSE.
           DISPLAY "                                  " LINE 24 
               POSITION 47 REVERSE
           PERFORM RUT-ACEP  
           GO 30 40 50 60 70 
             DEPENDING OP.
       30. CALL "ALTASOC"
           CANCEL "ALTASOC"
           GO 80. 
       40. CALL "BAJASOC"
           CANCEL "BAJASOC"
           GO 80.
       50. CALL "MODISOC"
           CANCEL "MODISOC"
           GO 80.
       60. CALL "LISTASOC"
           CANCEL "LISTASOC"
           GO 80.
       70. EXIT PROGRAM.
       80. GO 20.

       RUT-ACEP SECTION.
       1A. 
       2A. ACCEPT OP LINE 24 POSITION 46 REVERSE PROMPT ECHO TAB
             NO BEEP. 
           IF OP < 1 OR > 5 GO 2A.
       3A. EXIT.