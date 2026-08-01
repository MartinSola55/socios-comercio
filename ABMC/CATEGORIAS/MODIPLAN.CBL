       IDENTIFICATION DIVISION.
       PROGRAM-ID. MODIPLAN.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA. 
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PLANES ASSIGN TO RANDOM "A0000002.DAT"
                  ORGANIZATION INDEXED
                  ACCESS RANDOM
                  RECORD KEY NRO-P
                  ALTERNATE RECORD KEY PLAN-P 
                  FILE STATUS FSI.
       DATA DIVISION.
       FILE SECTION.
           COPY "L0000002".
       WORKING-STORAGE SECTION.
       01  FSI			PIC XX.
       01  RESP			PIC X.
       01  LIN                  PIC 99.
       01  I                    PIC 9(5).
       01  NRO-W                PIC ZZZ9.
       01  IMP1-W               PIC $ZZZ9,99.  
       PROCEDURE DIVISION.
       DECLARATIVES.
       00 SECTION.
           USE AFTER STANDARD ERROR PROCEDURE ON PLANES.
       END DECLARATIVES.
       02 SECTION.
       10. OPEN I-O PLANES
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
           INITIALIZE REG-PLA.
       20. PERFORM RUT-CL1.
           PERFORM RUT-ACEP.           
           IF RESP = "S" OR "s" GO 40.
       30. GO 50.
       40. REWRITE REG-PLA.
           IF FSI NOT = "00" AND "02" PERFORM RUT-FS.
       50. DISPLAY "        " LINE 24 POSITION 01 REVERSE
            DISPLAY "DESEA VOLVER A MODIFICAR <S/N> " LINE 24
             POSITION 9 REVERSE
           DISPLAY "                                " LINE 24 
                POSITION 39 REVERSE
           DISPLAY "            " LINE 24 POSITION 69 REVERSE 
            PERFORM RUT-RESP
            IF RESP = "S" OR "s" GO 20.
       60. CLOSE PLANES.       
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
           CLOSE PLANES.
       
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
                LINE 02 POSITION 7
             DISPLAY "- Modificaciones de Planes  " LINE 2 POSITION 0
             DISPLAY "                                     " LINE 09
                POSITION 21 LOW
             DISPLAY "  INGRESE NUMERO DE PLAN.....:       " LINE 10 
                POSITION 21 LOW
             DISPLAY "                                     " LINE 11
                POSITION 21 LOW.
       3CL1. ACCEPT NRO-P LINE 10 POSITION 52 PROMPT ECHO TAB NO BEEP.
             IF NRO-P < 0 OR = 0 OR > 99 GO 3CL1. 
       4CL1. READ PLANES.
             IF FSI NOT = "00"
                 GO 3CL1.
       5CL1. EXIT.


       RUT-ACEP SECTION.
       1AC. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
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
               LINE 02 POSITION 7
           DISPLAY "- Modificaciones de Planes  " LINE 2 POSITION 0
           PERFORM VARYING LIN FROM 6 BY 1 UNTIL LIN > 16
               DISPLAY ALL "²" SIZE 52 LINE LIN POSITION 15
           END-PERFORM.
           DISPLAY "                   " LINE 7 POSITION 16
           DISPLAY "                               " LINE 7 
               POSITION 0
           DISPLAY " * NUMERO DE PLAN..:" LINE 8 POSITION 16 LOW 
           DISPLAY "                              " LINE 8 
               POSITION 0
           DISPLAY NRO-P LINE 8 POSITION 37
           DISPLAY "                   " LINE 9 POSITION 16
           DISPLAY "                               " LINE 9 
               POSITION 0
           DISPLAY " * TIPO DE PLAN....:" LINE 10 POSITION 16 LOW
           DISPLAY "                              " LINE 10 
               POSITION 0
           DISPLAY PLAN-P LINE 10 POSITION 37
           DISPLAY "                   " LINE 11 POSITION 16
           DISPLAY "                               " LINE 11 
               POSITION 0
           DISPLAY " * NOMBRE DEL PLAN.:" LINE 12 POSITION 16 LOW
           DISPLAY "                              " LINE 12
               POSITION 0
           DISPLAY NOMB-P LINE 12 POSITION 37
           DISPLAY "                   " LINE 13 POSITION 16
           DISPLAY "                               " LINE 13 
               POSITION 0
           DISPLAY " * IMPORTE.........:" LINE 14 POSITION 16 LOW
           DISPLAY "                              " LINE 14
               POSITION 0
           MOVE IMP-P TO IMP1-W
           DISPLAY IMP1-W LINE 14 POSITION 37
           DISPLAY "                   " LINE 15 POSITION 16
           DISPLAY "                               " LINE 15 
               POSITION 0.
       2AC. 
       3AC. ACCEPT PLAN-P LINE 10 POSITION 37 UPDATE PROMPT NO BEEP,
                CONTROL "UPPER"
            DISPLAY PLAN-P LINE 10 POSITION 37
            IF PLAN-P = SPACES GO 3AC.
       4AC. 
       5AC. ACCEPT NOMB-P LINE 12 POSITION 37 UPDATE PROMPT NO BEEP
            DISPLAY NOMB-P LINE 12 POSITION 37
            IF NOMB-P = SPACES GO 5AC.
       6AC. 
       7AC. ACCEPT IMP-P LINE 14 POSITION 37 UPDATE NO BEEP
            MOVE IMP-P TO IMP1-W
            DISPLAY IMP1-W LINE 14 POSITION 37
            IF IMP-P < 0 OR = 0 OR > 9999,99 GO 7AC.
       8AC.
       9AC. DISPLAY "                        " LINE 24 
               POSITION 01 REVERSE
             DISPLAY "CONFIRMA <S/N>    " LINE 24 POSITION 24 REVERSE
             DISPLAY "                              " LINE 24
                  POSITION 40 REVERSE
             DISPLAY "           " LINE 24 POSITION 70 REVERSE               
             PERFORM RUT-RESP.
             IF RESP = "N" OR "n" GO 2AC.
       10AC. EXIT. 


       RUT-FS SECTION.
       1FS. IF FSI = "22" GO 3FS.
       2FS. GO 4FS.
       3FS. DISPLAY " PLAN YA EXISTENTE "  LINE 25 POSITION 30 BLINK.
       4FS. EXIT.