       IDENTIFICATION DIVISION.
       PROGRAM-ID. BAJASOC.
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
       01  OPC			PIC 9.
       01  RESP			PIC X.
       01  I			PIC 9(5).
       01  LIN                  PIC 99.
       PROCEDURE DIVISION.
       DECLARATIVES.
       00 SECTION.
           USE AFTER STANDARD ERROR PROCEDURE ON SOCIOS.
       END DECLARATIVES.
       02 SECTION.
       10. OPEN I-O SOCIOS
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
       20. PERFORM RUT-CL1.
           DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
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
           DISPLAY "- Baja de Comercios  " LINE 2 POSITION 0.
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
       80. DISPLAY "                        " LINE 24 
                POSITION 01 REVERSE
            DISPLAY "CONFIRMA <S/N>      " LINE 24 POSITION 24 REVERSE
            DISPLAY "                                         " 
                 LINE 24 POSITION 40 REVERSE
            PERFORM RUT-RESP.
            IF RESP = "S" OR "s" GO 100.
       90.  GO 110. 
       100. DELETE SOCIOS.
            IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
       110.  DISPLAY "      " LINE 24 POSITION 01 REVERSE
            DISPLAY "DESEA VOLVER A DAR DE BAJA <S/N> " LINE 24 
               POSITION 7 REVERSE
            DISPLAY "            " LINE 24 POSITION 39 REVERSE
            DISPLAY "                  " LINE 24 POSITION 49 REVERSE
            PERFORM RUT-RESP
            IF RESP = "S" OR "s" GO 20.
       120.  CLOSE SOCIOS.
             IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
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
                LINE 02 POSITION 10
             DISPLAY "- Baja de Comercios " LINE 2 POSITION 0
             DISPLAY "                                     " LINE 09
                POSITION 21 LOW
             DISPLAY "  INGRESE NUMERO DE COMERCIO:        " LINE 10 
                POSITION 21 LOW
             DISPLAY "                                     " LINE 11
                POSITION 21 LOW.
       3CL1. ACCEPT NRO LINE 10 POSITION 52 PROMPT ECHO TAB NO BEEP.
             IF NRO < 0 OR = 0 OR > 9999 GO 3CL1.
       4CL1. READ SOCIOS.
             IF FSI NOT = "00"
                 GO 3CL1.
       5CL1. EXIT.
