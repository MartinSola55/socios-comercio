       IDENTIFICATION DIVISION.
       PROGRAM-ID. MODISOC.
       ENVIRONMENT DIVISION.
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
       01  LIN                  PIC 99.
       01  I                    PIC 9(5).
       01  NRO-W                PIC 9(5).
       01  CONT                 PIC 99.
       01  LINEA                PIC 99.
       PROCEDURE DIVISION.
       DECLARATIVES.
       00 SECTION.
           USE AFTER STANDARD ERROR PROCEDURE ON SOCIOS.
       END DECLARATIVES.
       02 SECTION.
       10P. OPEN I-O SOCIOS
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
       20P. MOVE ZEROS TO NRO-W 
           PERFORM RUT-CL1.
           PERFORM RUT-ACEP.           
           IF RESP = "S" OR "s" GO 40P.
       30P. GO 50P.
       40P. REWRITE REG-SOC.
            IF FSI NOT = "00" AND "02" PERFORM R99-ERROR STOP RUN.
       50P. DISPLAY "        " LINE 24 POSITION 01 REVERSE
            DISPLAY "DESEA VOLVER A MODIFICAR <S/N> " LINE 24
             POSITION 9 REVERSE
           DISPLAY "                                " LINE 24 
                POSITION 39 REVERSE
           DISPLAY "            " LINE 24 POSITION 69 REVERSE 
            PERFORM RUT-RESP
            IF RESP = "S" OR "s" GO 20P.
       60P. CLOSE SOCIOS.       
            EXIT PROGRAM.
            STOP RUN. 

       RUT-RESP SECTION.
       1R.
       2R. ACCEPT RESP LINE 24 POSITION 40 PROMPT ECHO TAB NO BEEP.
           IF NOT (RESP = "S" OR "s" OR "N" OR "n" ) GO 2R. 
       3R. EXIT.
   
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
 

       RUT-CL1 SECTION.
       1CL1.
       2CL1. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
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
                LINE 02 POSITION 5
             DISPLAY "- Modificaciones de Comercios " LINE 2 POSITION 0
             DISPLAY "                                     " LINE 09
                POSITION 21 LOW
             DISPLAY "  INGRESE NUMERO DE COMERCIO:        " LINE 10 
                POSITION 21 LOW
             DISPLAY "                                     " LINE 11
                POSITION 21 LOW.
       3CL1. ACCEPT NRO LINE 10 POSITION 52 PROMPT ECHO TAB NO BEEP
             MOVE NRO TO NRO-W
             IF NRO < 0 OR = 0 OR > 99999 GO 3CL1.
       4CL1. READ SOCIOS.
             IF FSI NOT = "00"
                 GO 3CL1.
       5CL1. EXIT.


       RUT-ACEP SECTION.
       10.  DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.            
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
               LINE 02 POSITION 5
            DISPLAY "- Modificaciones de Comercios " LINE 2 POSITION 0.
       40. DISPLAY "* NRO DE COMERCIO.:" LINE 7 POSITION 15 LOW 
           DISPLAY "                              " LINE 7 
               POSITION 35
           DISPLAY NRO LINE 7 POSITION 35.
           DISPLAY "* NOMBRE..........:" LINE 9 POSITION 15 LOW
           DISPLAY "                              " LINE 9 
               POSITION 35
           DISPLAY NOMB LINE 9 POSITION 35
           DISPLAY "* DOMICILIO.......:" LINE 11 POSITION 15 LOW
           DISPLAY "                              " LINE 11 
               POSITION 35
           DISPLAY DOM LINE 11 POSITION 35
           DISPLAY "* LOCALIDAD.......:" LINE 13 POSITION 15 LOW
           DISPLAY "                              " LINE 13 
               POSITION 35
           DISPLAY LOC LINE 13 POSITION 35
           DISPLAY "* CATEGORIA.......:" LINE 15 POSITION 15 LOW
           DISPLAY "                              " LINE 15
               POSITION 35
           DISPLAY CAT LINE 15 POSITION 35.
       80. PERFORM RUT-DAT.
       90. DISPLAY "                        " LINE 24 
               POSITION 01 REVERSE
           DISPLAY "CONFIRMA <S/N>    " LINE 24 POSITION 24 REVERSE
           DISPLAY "                              " LINE 24
                POSITION 40 REVERSE
           DISPLAY "           " LINE 24 POSITION 70 REVERSE               
           PERFORM RUT-RESP.
           IF RESP = "s" OR "S" GO 110.
       100. PERFORM RUT-SOCIOS
            GO 10.
       110. EXIT. 

       RUT-DAT SECTION.
       2D. DISPLAY "                          " LINE 24 
               POSITION 1 REVERSE
           DISPLAY " Ingrese Nombre del Comercio " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                         " LINE 24
                 POSITION 0 REVERSE.
       3D. ACCEPT NOMB LINE 9 POSITION 35 UPDATE
               NO BEEP, CONTROL "UPPER".
           DISPLAY NOMB LINE 9 POSITION 35.           
       4D. DISPLAY "                              " LINE 24 
               POSITION 1 REVERSE
           DISPLAY " Ingrese Domicilio " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                               " LINE 24
                 POSITION 0 REVERSE.
       5D. ACCEPT DOM LINE 11 POSITION 35 UPDATE NO BEEP.
           DISPLAY DOM LINE 11 POSITION 35.
       6D. DISPLAY "                              " LINE 24 
               POSITION 1 REVERSE.
           DISPLAY " Ingrese Localidad " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                               " LINE 24
                POSITION 0 REVERSE.
       7D. ACCEPT LOC LINE 13 POSITION 35 UPDATE
                NO BEEP, CONTROL "UPPER".
           DISPLAY LOC LINE 13 POSITION 35.
       10D. DISPLAY "                             " LINE 24 
               POSITION 1 REVERSE
            DISPLAY " Ingrese Categor¡a " LINE 24 
               POSITION 0 REVERSE
           DISPLAY "                              " LINE 24
                 POSITION 0 REVERSE.
       11D. ACCEPT CAT LINE 15 POSITION 35 UPDATE
                NO BEEP, CONTROL "UPPER".
           DISPLAY CAT LINE 15 POSITION 35
           IF NOT (CAT = 1 OR 2 OR 3 OR 4) GO 11D.
       12D. EXIT.


       RUT-SOCIOS SECTION.
       1S. MOVE NRO-W TO NRO
           READ SOCIOS
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
       2S. EXIT. 