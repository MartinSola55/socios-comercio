       IDENTIFICATION DIVISION.
       PROGRAM-ID. CLAVE.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  CLAVE   PIC X(6).
       01  LIN     PIC 99.
       SCREEN SECTION.
       01  P1.
           02 PIRULO		PIC X(6) TO CLAVE SECURE
              LINE 12 COLUMN 52.
       PROCEDURE DIVISION.
       02 SECTION.
       10.
       20. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
           PERFORM VARYING LIN FROM 1 BY 1 UNTIL LIN > 23
                  DISPLAY ALL "±" SIZE 80 LINE LIN POSITION 1
           END-PERFORM.
           PERFORM VARYING LIN FROM 2 BY 1 UNTIL LIN > 22
                  DISPLAY ALL "°" SIZE 78 LINE LIN POSITION 2
           END-PERFORM.
           PERFORM VARYING LIN FROM 3 BY 1 UNTIL LIN > 21
                  DISPLAY ALL "±" SIZE 76 LINE LIN POSITION 3
           END-PERFORM.
           DISPLAY " CUERPO BOMBEROS VOLUNTARIOS SAN CARLOS " 
               LINE 02 POSITION 21
            PERFORM VARYING LIN FROM 9 BY 1 UNTIL LIN > 15
                  DISPLAY ALL "°"  SIZE 40 LINE LIN POSITION 24
            END-PERFORM.
            PERFORM VARYING LIN FROM 10 BY 1 UNTIL LIN > 14
                  DISPLAY ALL  "²"  SIZE 40 LINE LIN POSITION 22
            END-PERFORM.
            DISPLAY "                                     " LINE 11 
                  POSITION 24
            DISPLAY "  INGRESE CLAVE DE ACCESO:           " LINE 12 
                  POSITION 24 
            DISPLAY "                                     " LINE 13 
                  POSITION 24.
       2CV. MOVE SPACES TO CLAVE
            MOVE ALL "*" TO PIRULO
            ACCEPT P1
            IF CLAVE = "317495" GO 3CV.
            GO 2CV. 
       3CV. CALL "MENU".
       4CV. EXIT PROGRAM. 