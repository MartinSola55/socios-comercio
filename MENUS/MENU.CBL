       IDENTIFICATION DIVISION.
       PROGRAM-ID. MENU.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  OP PIC 9.
       01  LIN	PIC 99.
       01  FECHAW.
           02 ANIOW             PIC 99.
           02 MESW              PIC 99.
           02 DIAW              PIC 99.     
       PROCEDURE DIVISION.
       02 SECTION.
       10.
       20. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
           PERFORM VARYING LIN FROM 1 BY 1 UNTIL LIN > 23
                  DISPLAY ALL "±" SIZE 80 LINE LIN POSITION 1
           END-PERFORM.
           PERFORM VARYING LIN FROM 2 BY 1 UNTIL LIN > 23
              DISPLAY ALL "°" SIZE 78 LINE LIN POSITION 2 
           END-PERFORM.
           PERFORM VARYING LIN FROM 9 BY 1 UNTIL LIN > 19
                 DISPLAY ALL  "²" SIZE 34 LINE LIN POSITION 23
           END-PERFORM.
           DISPLAY " CUERPO BOMBEROS VOLUNTARIOS SAN CARLOS " 
               LINE 02 POSITION 12
           DISPLAY "- Men£ Principal " LINE 2 POSITION 0
           DISPLAY " SOCIOS COMERCIALES " LINE 5 POSITION 30
           ACCEPT FECHAW FROM DATE
           DISPLAY " Fecha: " LINE 6 POSITION 60
           DISPLAY DIAW LINE 6 POSITION 0
           DISPLAY "/" LINE 6 POSITION 0
           DISPLAY MESW LINE 6 POSITION 0
           DISPLAY "/" LINE 6 POSITION 0
           DISPLAY ANIOW LINE 6 POSITION 0
           DISPLAY "                                "
             LINE 10 POSITION 24 REVERSE  
           DISPLAY " 1) Comercios                   "
             LINE 11 POSITION 24 REVERSE                  
           DISPLAY "                                "
             LINE 12 POSITION 24 REVERSE  
           DISPLAY " 2) Categor¡as                  "
             LINE 13 POSITION 24 REVERSE
           DISPLAY "                                "
             LINE 14 POSITION 24 REVERSE  
           DISPLAY " 3) Emisi¢n de Recibos          "
             LINE 15 POSITION 24 REVERSE 
           DISPLAY "                                "
             LINE 16 POSITION 24 REVERSE  
           DISPLAY " 4) Sistema Operativo           "
             LINE 17 POSITION 24 REVERSE.
           DISPLAY "                                "
             LINE 18 POSITION 24 REVERSE  
           DISPLAY "                              " LINE 24 
               POSITION 01 REVERSE
           DISPLAY "  INGRESE OPCION:    " LINE 24 POSITION 28
                     REVERSE.
           DISPLAY "                                  " LINE 24 
               POSITION 47 REVERSE
           DISPLAY " Vanina F.Chalita " LINE 23 POSITION 62 
           PERFORM RUT-ACEP  
           GO 30 40 50 60 DEPENDING OP.
       30. CALL "MENU1"
           CANCEL "MENU1"
           GO 70. 
       40. CALL "MENU2"
           CANCEL "MENU2"
           GO 70.
       50. CALL "MENU3"
           CANCEL "MENU3"
           GO 70.
       60. EXIT PROGRAM.
       70. GO 20.

       RUT-ACEP SECTION.
       1A. 
       2A. ACCEPT OP LINE 24 POSITION 46 REVERSE PROMPT ECHO TAB
             NO BEEP. 
           IF OP < 1 OR > 4 GO 2A.
       3A. EXIT.