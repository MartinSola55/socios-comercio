       IDENTIFICATION DIVISION.
       PROGRAM-ID. ALTSOC.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA. 
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SOCIOS ASSIGN TO RANDOM "A0000001.DAT"
                  ORGANIZATION INDEXED
                  ACCESS RANDOM
                  RECORD KEY NRO
                  ALTERNATE RECORD KEY NOMB WITH DUPLICATES
                  ALTERNATE RECORD KEY CAT WITH DUPLICATES
                  FILE STATUS FSI.
       DATA DIVISION.
       FILE SECTION.
           COPY "L0000001".
       WORKING-STORAGE SECTION.
       01  FSI			PIC XX.
       01  RESP			PIC X.
       01  RESP1		PIC X.
       01  LIN                  PIC 99.
       01  LINEA                PIC 99.
       01  I                    PIC 9(5).
       01  NRO-W                PIC 99999.
       01  S1                   PIC 99.
       PROCEDURE DIVISION.
       DECLARATIVES.
       00 SECTION.
           USE AFTER STANDARD ERROR PROCEDURE ON SOCIOS.
       END DECLARATIVES.
       02 SECTION.
       10. OPEN I-O SOCIOS
            IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
       20. PERFORM RUT-CL
           PERFORM RUT-DAT.
       25. IF RESP1 = "S" OR "s" GO 40.
       30. GO 50.
       40. WRITE REG-SOC.
           IF FSI NOT = "00" AND "02" PERFORM R99-ERROR STOP RUN.
       50. DISPLAY "      " LINE 24 POSITION 1 REVERSE
            DISPLAY "DESEA CONTINUAR INGRESANDO <S/N> " LINE 24 
               POSITION 7 REVERSE
            DISPLAY "                                         " 
               LINE 24 POSITION 40 REVERSE
           PERFORM RUT-RESP.
       51. IF RESP = "N" OR "n" GO 60.
       51. IF S1 = 1 GO 55.
       52. GO 20.
       55. PERFORM RUT-MODI
           GO 25.  
       60. CLOSE SOCIOS
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
           EXIT PROGRAM.       
           STOP RUN. 

       RUT-RESP SECTION.
       1R.
       2R. ACCEPT RESP LINE 24 POSITION 40 PROMPT ECHO TAB NO BEEP.
           IF NOT (RESP = "S" OR "s" OR "N" OR "n" ) GO 2R. 
       3R. EXIT.

       RUT-RESP1 SECTION.
       1R1. MOVE ZEROS TO S1.
       2R1. ACCEPT RESP1 LINE 24 POSITION 40 PROMPT ECHO TAB NO BEEP.
            IF NOT (RESP1 = "S" OR "s" OR "N" OR "n" ) GO 2R1. 
       3R1. IF RESP1 = "n" OR "N" GO 5R1.
       4R1. GO 6R1.
       5R1. MOVE 1 TO S1.
       6R1. EXIT.
   
       R99-ERROR SECTION.
       1E. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
           DISPLAY "ERROR DE ARCHIVOS" LINE 05 POSITION 20.
           DISPLAY " FILE STATUS INDEXADO: " LINE 10 POSITION 20
           DISPLAY FSI LINE 10 POSITION 42 REVERSE.
           PERFORM RUT-CTROL.
           CLOSE SOCIOS.
       
       RUT-CTROL SECTION.
       1C. MOVE 0 TO I.
       2C. ADD  1 TO I 
           IF I < 10000 GO 2C.
       3C. EXIT.
 
       RUT-CL SECTION.
       1CL. MOVE 0 TO NRO.
       2CL. ADD 1 TO NRO
            READ SOCIOS.
            IF FSI = "00" GO 2CL.
       3CL. EXIT.

      
       RUT-DAT SECTION.
       1D. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
           PERFORM VARYING LIN FROM 1 BY 1 UNTIL LIN > 23
                  DISPLAY ALL "°" SIZE 80 LINE LIN POSITION 01
           END-PERFORM.
           PERFORM VARYING LIN FROM 2 BY 1 UNTIL LIN > 22
               DISPLAY ALL "²" SIZE 78 LINE LIN POSITION 02
           END-PERFORM.
           PERFORM VARYING LIN FROM 3 BY 1 UNTIL LIN > 21
                  DISPLAY ALL "±" SIZE 76 LINE LIN POSITION 03
           END-PERFORM.
           DISPLAY " CUERPO BOMBEROS VOLUNTARIOS SAN CARLOS " 
               LINE 02 POSITION 10
           DISPLAY "- Alta de Comercios  " LINE 2 POSITION 0
           DISPLAY "* NRO DE COMERCIO.:" LINE 7 POSITION 15 LOW 
           DISPLAY "                              " LINE 7 
               POSITION 35
           DISPLAY "* NOMBRE..........:" LINE 9 POSITION 15 LOW
           DISPLAY "                              " LINE 9 
               POSITION 35
           DISPLAY "* DOMICILIO.......:" LINE 11 POSITION 15 LOW
           DISPLAY "                              " LINE 11 
               POSITION 35
           DISPLAY "* LOCALIDAD.......:" LINE 13 POSITION 15 LOW
           DISPLAY "                              " LINE 13 
               POSITION 35
           DISPLAY "* CATEGORIA.......:" LINE 15 POSITION 15 LOW
           DISPLAY "                              " LINE 15 
               POSITION 35
           MOVE NRO TO NRO-W
           DISPLAY NRO-W LINE 7 POSITION 35.
       2D. DISPLAY "                         " LINE 24 
               POSITION 1 REVERSE
           DISPLAY " Ingrese Nombre del Comercio " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                          " LINE 24
                 POSITION 0 REVERSE.
       3D. ACCEPT NOMB LINE 9 POSITION 35 PROMPT ECHO
                TAB NO BEEP, CONTROL "UPPER".
           DISPLAY NOMB LINE 9 POSITION 35.           
       4D. DISPLAY "                              " LINE 24 
               POSITION 1 REVERSE
           DISPLAY " Ingrese Domicilio " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                               " LINE 24
                 POSITION 0 REVERSE.
       5D. ACCEPT DOM LINE 11 POSITION 35 PROMPT ECHO NO BEEP.
           DISPLAY DOM LINE 11 POSITION 35.
           DISPLAY "                              " LINE 24 
               POSITION 1 REVERSE.
       6D. DISPLAY " Ingrese Localidad " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                               " LINE 24
                POSITION 0 REVERSE.
       7D. ACCEPT LOC LINE 13 POSITION 35 PROMPT ECHO
                TAB NO BEEP, CONTROL "UPPER".
           DISPLAY LOC LINE 13 POSITION 35.
       9D. DISPLAY "                             " LINE 24 
               POSITION 1 REVERSE
           DISPLAY " Ingrese Categor¡a " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                             " LINE 24
                 POSITION 0 REVERSE.
       10D. ACCEPT CAT LINE 15 POSITION 35 PROMPT ECHO
                NO BEEP, CONTROL "UPPER".
            DISPLAY CAT LINE 15 POSITION 35
            IF NOT (CAT = 1 OR 2 OR 3 OR 4) GO 10D.
       11D. DISPLAY "                        " LINE 24 
               POSITION 01 REVERSE
            DISPLAY "CONFIRMA <S/N>      " LINE 24 POSITION 24 REVERSE
            DISPLAY "                                         " 
                 LINE 24 POSITION 40 REVERSE
            PERFORM RUT-RESP1.
       12D. EXIT. 



       RUT-MODI SECTION.
       1M. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
           PERFORM VARYING LIN FROM 1 BY 1 UNTIL LIN > 23
                  DISPLAY ALL "°" SIZE 80 LINE LIN POSITION 01
           END-PERFORM.
           PERFORM VARYING LIN FROM 2 BY 1 UNTIL LIN > 22
               DISPLAY ALL "²" SIZE 78 LINE LIN POSITION 02
           END-PERFORM.
           PERFORM VARYING LIN FROM 3 BY 1 UNTIL LIN > 21
                  DISPLAY ALL "±" SIZE 76 LINE LIN POSITION 03
           END-PERFORM.
           DISPLAY " CUERPO BOMBEROS VOLUNTARIOS SAN CARLOS " 
               LINE 02 POSITION 10
           DISPLAY "- Alta de Comercios  " LINE 2 POSITION 0
           DISPLAY "* NRO DE COMERCIO.:" LINE 7 POSITION 15 LOW 
           DISPLAY "                              " LINE 7 
               POSITION 35
           DISPLAY "* NOMBRE..........:" LINE 9 POSITION 15 LOW
           DISPLAY "                              " LINE 9 
               POSITION 35
           DISPLAY "* DOMICILIO.......:" LINE 11 POSITION 15 LOW
           DISPLAY "                              " LINE 11 
               POSITION 35
           DISPLAY "* LOCALIDAD.......:" LINE 13 POSITION 15 LOW
           DISPLAY "                              " LINE 13 
               POSITION 35
           DISPLAY "* CATEGORIA.......:" LINE 15 POSITION 15 LOW
           DISPLAY "                              " LINE 15 
               POSITION 35
           MOVE NRO TO NRO-W
           DISPLAY NRO-W LINE 7 POSITION 35.
       2M. DISPLAY "                         " LINE 24 
               POSITION 1 REVERSE
           DISPLAY " Ingrese Nombre del Comercio " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                          " LINE 24
                 POSITION 0 REVERSE.
       3M. ACCEPT NOMB LINE 9 POSITION 35 UPDATE 
                  NO BEEP, CONTROL "UPPER".
           DISPLAY NOMB LINE 9 POSITION 35.           
       4M. DISPLAY "                              " LINE 24 
               POSITION 1 REVERSE
           DISPLAY " Ingrese Domicilio " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                               " LINE 24
                 POSITION 0 REVERSE.
       5M. ACCEPT DOM LINE 11 POSITION 35 UPDATE NO BEEP.
           DISPLAY DOM LINE 11 POSITION 35.
           DISPLAY "                              " LINE 24 
               POSITION 1 REVERSE.
       6M. DISPLAY " Ingrese Localidad " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                               " LINE 24
                POSITION 0 REVERSE.
       7M. ACCEPT LOC LINE 13 POSITION 35 UPDATE
                  NO BEEP, CONTROL "UPPER".
           DISPLAY LOC LINE 13 POSITION 35.
       9M. DISPLAY "                              " LINE 24 
               POSITION 1 REVERSE
           DISPLAY " Ingrese Categor¡a " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                              " LINE 24
                 POSITION 0 REVERSE.
       10M. ACCEPT CAT LINE 15 POSITION 35 UPDATE
                NO BEEP, CONTROL "UPPER".
           DISPLAY CAT LINE 15 POSITION 35
           IF NOT (CAT = 1 OR 2 OR 3) GO 10M.
       11M. DISPLAY "                        " LINE 24 
               POSITION 01 REVERSE
            DISPLAY "CONFIRMA <S/N>      " LINE 24 POSITION 24 REVERSE
            DISPLAY "                                         " 
                LINE 24 POSITION 40 REVERSE
            PERFORM RUT-RESP1. 
       12M. EXIT.