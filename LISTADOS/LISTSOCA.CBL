       IDENTIFICATION DIVISION.
       PROGRAM-ID. LISTSOCA.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA. 
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SOCIOS ASSIGN TO RANDOM "A0000001.DAT"
                  ORGANIZATION INDEXED
                  ACCESS DYNAMIC
                  RECORD KEY NRO
                  ALTERNATE RECORD KEY NOMB WITH DUPLICATES
                  ALTERNATE RECORD KEY CAT WITH DUPLICATES
                  FILE STATUS FSI.
           SELECT LISTA ASSIGN TO PRINT "PRINTER".
       DATA DIVISION.
       FILE SECTION.
           COPY "L0000001".
       FD  LISTA LABEL RECORD IS OMITTED.
       01  RENG PIC X(132).     
       WORKING-STORAGE SECTION.
       01  FSI			PIC XX.
       01  OPC			PIC 9.
       01  RESP			PIC X.
       01  I			PIC 9(6).
       01  LIN			PIC 99. 
       01  LIN1 		PIC 99. 
       01  DESDE        	PIC X.
       01  HASTA        	PIC X.
       01  S2                   PIC 9.
       01  S3                   PIC 9.
       01  S                    PIC 9.
       01  C-LIN	        PIC 99.
       01  C-PAG                PIC 99.
       01  FECH-W.
           02 AA-W               PIC 99.
           02 MM-W               PIC 99.
           02 DD-W               PIC 99.
       01  HORA-W.
           02 H-W               PIC 99.
           02 M-W               PIC 99.
           02 S-W               PIC 99.
       01  CONT-1               PIC 9(4).
       01  CONT-2               PIC 9(4).
       01  CONT-3               PIC 9(4).
       01  CONT-4               PIC 9(4).
       01  ACUM                 PIC 9(5).
       01  CV                   PIC X.
       01  FECHAW.
           02 ANIOW             PIC 99.
           02 MESW              PIC 99.
           02 DIAW              PIC 99.     
       01  FECHA                PIC 9(6).
       01  FECHAW1              PIC 9(6).
       01  CONT                 PIC 99.
       01  TOT                  PIC 9(6).
       01  R0.
           02 FILLER PIC X(30) VALUE "~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~".
           02 FILLER PIC X(30) VALUE "~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~".
           02 FILLER PIC X(20) VALUE "~~~~~~~~~~~~~~~~~~~~".
           02 FILLER PIC X(30) VALUE "~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~".
           02 FILLER PIC X(20) VALUE "~~~~~~~~~~~~~~~~~~~~".
       01  R00.
           02 FILLER PIC X(30) VALUE SPACES.
       01  R1.
           02 FILLER PIC X(15) VALUE SPACES. 
           02 FILLER PIC X(27) VALUE "CUERPO BOMBEROS VOLUNTARIOS".
           02 FILLER PIC X(14) VALUE " DE SAN CARLOS".
           02 FILLER PIC X(5) VALUE SPACES.
           02 FILLER PIC X(7) VALUE "Fecha: ".
           02 DD-R1 PIC 99.
           02 FILLER PIC X VALUE "/".
           02 MM-R1 PIC 99.
           02 FILLER PIC X VALUE "/".
           02 AA-R1 PIC 99.
           02 FILLER PIC X(5) VALUE SPACES.
           02 FILLER PIC X(6) VALUE "Hora: ".
           02 H-R1 PIC 99.
           02 FILLER PIC X VALUE ":".
           02 M-R1 PIC 99.
           02 FILLER PIC X VALUE ":".
           02 S-R1 PIC 99.
           02 FILLER PIC X(10) VALUE SPACES.
           02 FILLER PIC X(5) VALUE "Pag: ".
           02 PAG-R1 PIC 99.
       01  R2.
           02 FILLER PIC X(27) VALUE SPACES.
           02 FILLER PIC X(18) VALUE "Socios Comerciales".
           02 FILLER PIC X(15) VALUE SPACES.
           02 FILLER PIC X VALUE "-".
           02 FILLER PIC X(15) VALUE SPACES.
           02 FILLER PIC X(18) VALUE "Listado Alfab‚tico".
       01  R3.
           02 FILLER PIC X(4) VALUE "NRO.".
           02 FILLER PIC X(5) VALUE SPACES.
           02 FILLER PIC X(6) VALUE "NOMBRE".
           02 FILLER PIC X(30) VALUE SPACES.
           02 FILLER PIC X(9) VALUE "DOMICILIO".
           02 FILLER PIC X(20) VALUE SPACES.
           02 FILLER PIC X(9) VALUE "LOCALIDAD".
           02 FILLER PIC X(25) VALUE SPACES.
           02 FILLER PIC X(9) VALUE "CATEGORIA".
       01  R4.  
           02 NRO-R4 PIC 9999.
           02 FILLER PIC X(5) VALUE SPACES.
           02 NOM-R4 PIC X(30).
           02 FILLER PIC X(6) VALUE SPACES.
           02 DOM-R4 PIC X(25). 
           02 FILLER PIC X(4) VALUE SPACES.
           02 LOC-R4 PIC X(20).
           02 FILLER PIC X(18) VALUE SPACES.
           02 CAT-R4 PIC 99.
       01  R6.
           02 FILLER PIC X(25) VALUE "Total Categor¡a 1:  ".
           02 CONTA-R6 PIC 9(4).
       01  R7.
           02 FILLER PIC X(25) VALUE "Total Categor¡a 2:  ".
           02 CONTA-R7 PIC 9(4).
       01  R8.
           02 FILLER PIC X(25) VALUE "Total Categor¡a 3:  ".
           02 CONTA-R8 PIC 9(4).
       01  R9.
           02 FILLER PIC X(25) VALUE "Total Categor¡a 4:  ".
           02 CONTA-R9 PIC 9(4).
       01  R16.
           02 FILLER PIC X(28) VALUE "Total General de Comercios: ".
           02 ACUM-R16 PIC 9(5).
       PROCEDURE DIVISION.
       DECLARATIVES.
       00 SECTION.
           USE AFTER STANDARD ERROR PROCEDURE ON SOCIOS LISTA.
       END DECLARATIVES.
       02 SECTION.
       10. OPEN I-O SOCIOS.
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
           OPEN OUTPUT LISTA.
           MOVE ZEROS TO DESDE HASTA S2.
       20. MOVE 0 TO C-LIN C-PAG
           PERFORM RUT-D-H
           IF S2 = 1 GO 50.
       30. DISPLAY "                " LINE 24 POSITION 01 REVERSE
           DISPLAY "DESEA VOLVER A LISTAR? S/N :   " LINE 24 
            POSITION 16 REVERSE
           DISPLAY "                                   " LINE 24
              POSITION 46 REVERSE
            PERFORM RUT-RESP.
            IF RESP = "n" OR "N" GO 50.
       40. CLOSE SOCIOS LISTA
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
           GO 10.
       50. CLOSE SOCIOS LISTA
            IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
            EXIT PROGRAM
            STOP RUN.        


       RUT-D-H SECTION.
       1DH. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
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
                LINE 02 POSITION 4
            DISPLAY "- Listado Alfab‚tico de Comercios " LINE 2 
                          POSITION 0.
       2DH. DISPLAY "INGRESE RANGO A LISTAR" LINE 7 POSITION 29.
       3DH. DISPLAY "Letra Desde - Hasta " LINE 12 POSITION 05
            DISPLAY ". a ." LINE 12 POSITION 35    
            ACCEPT DESDE LINE 12 POSITION 35 PROMPT ECHO TAB
               NO BEEP, CONTROL "UPPER"
            ACCEPT HASTA LINE 12 POSITION 39 PROMPT ECHO TAB 
               NO BEEP, CONTROL "UPPER"
            IF DESDE GREATER HASTA GO 3DH.
       4DH. DISPLAY " SON CORRECTOS LOS DATOS INGRESADOS <S/N>" LINE 24
               POSITION 1 REVERSE
            DISPLAY "                                       " 
               LINE 24 POSITION 0 REVERSE
            PERFORM RUT-RESP.
            IF RESP = "N" OR "n" GO 6DH.
       5DH. PERFORM RUT-IMP. 
       6DH. PERFORM RUT-CV.
            MOVE 1 TO S2    
            IF CV = "c" OR "C" GO 1DH.
       7DH. EXIT.

       RUT-IMP SECTION.
       0IN. MOVE ZEROS TO CONT-1 CONT-2 CONT-3 CONT-4 ACUM
            MOVE DESDE TO NOMB
            MOVE ZEROS TO C-PAG
            START SOCIOS KEY NOT < NOMB
            IF FSI = "00" GO 2IN.
       1IN. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
            DISPLAY "* * * * * * * * * * * * * * * * * *" LINE 05 
            POSITION 23.
            DISPLAY "*                                 *" LINE 06
            POSITION 23.
            DISPLAY "*       NO HAY REGISTROS EN       *" LINE 07
            POSITION 23.
            DISPLAY "*       RANGO  ESPECIFICADO       *" LINE 08
            POSITION 23.
            DISPLAY "*                                 *" LINE 09
            POSITION 23.
            DISPLAY "* * * * * * * * * * * * * * * * * *" LINE 10
            POSITION 23.
            PERFORM RUT-CTROL
            GO 12IN. 
       2IN. READ SOCIOS NEXT.
            IF FSI NOT = "00" AND "02" PERFORM R99-ERROR STOP RUN.
       4IN. PERFORM RUT-SALTO
            MOVE NRO TO NRO-R4
            MOVE NOMB TO NOM-R4
            MOVE DOM TO DOM-R4
            MOVE LOC TO LOC-R4 
            MOVE CAT TO CAT-R4
            PERFORM RUT-PLAN
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            WRITE RENG FROM R4.
       7IN. READ SOCIOS NEXT.
            IF FSI NOT = "00" AND "10" AND "02" PERFORM R99-ERROR 
               STOP RUN.
            IF FSI NOT = "10" AND NOMB NOT > HASTA GO 4IN.
       8IN. IF HASTA = "Z" GO 10IN.
       9IN. GO 11IN.
       10IN. IF FSI NOT = "10" GO 4IN.
       11IN. ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-1 TO CONTA-R6
            WRITE RENG FROM R00
            ADD 1 TO C-LIN
            WRITE RENG FROM R00
            ADD 1 TO C-LIN
            WRITE RENG FROM R00
            ADD 1 TO C-LIN
            WRITE RENG FROM R00
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            WRITE RENG FROM R6 BEFORE 0
            WRITE RENG FROM R6 BEFORE 1
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-2 TO CONTA-R7
            WRITE RENG FROM R7 BEFORE 0
            WRITE RENG FROM R7 BEFORE 1
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-3 TO CONTA-R8
            WRITE RENG FROM R8 BEFORE 0
            WRITE RENG FROM R8 BEFORE 1
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-4 TO CONTA-R9
            WRITE RENG FROM R9 BEFORE 0
            WRITE RENG FROM R9 BEFORE 1
            ADD 2 TO C-LIN
            PERFORM RUT-SALTO
            MOVE ACUM TO ACUM-R16
            WRITE RENG FROM R00
            WRITE RENG FROM R16 BEFORE 0
            WRITE RENG FROM R16 BEFORE 1.
       12IN. EXIT.


       RUT-SALTO SECTION.
       10S. IF C-LIN = 0 GO 60S.
       20S. IF C-LIN NOT < 69 GO 40S.
       30S. GO 50S.       
       40S. PERFORM RUT-TIT1.
       50S. GO 70S.
       60S. PERFORM RUT-TIT.
       70S. EXIT.



       RUT-TIT SECTION.
       9T. ACCEPT FECH-W FROM DATE
           MOVE DD-W TO DD-R1
           MOVE MM-W TO MM-R1
           MOVE AA-W TO AA-R1
           ACCEPT HORA-W FROM TIME
           MOVE H-W TO H-R1
           MOVE M-W TO M-R1
           MOVE S-W TO S-R1.
       10T. ADD 1 TO C-PAG
            MOVE C-PAG TO PAG-R1
            WRITE RENG FROM R1 BEFORE 0
            WRITE RENG FROM R1 BEFORE 1
            WRITE RENG FROM R2 BEFORE 0
            WRITE RENG FROM R2 BEFORE 1
            WRITE RENG FROM R0 BEFORE 0
            WRITE RENG FROM R0 BEFORE 1
            WRITE RENG FROM R3 BEFORE 0
            WRITE RENG FROM R3 BEFORE 1
            WRITE RENG FROM R0 BEFORE 0
            WRITE RENG FROM R0 BEFORE 1
            MOVE 5 TO C-LIN.
       11T. EXIT.

       RUT-TIT1 SECTION.
       9T1. ACCEPT FECH-W FROM DATE
           MOVE DD-W TO DD-R1
           MOVE MM-W TO MM-R1
           MOVE AA-W TO AA-R1
           ACCEPT HORA-W FROM TIME
           MOVE H-W TO H-R1
           MOVE M-W TO M-R1
           MOVE S-W TO S-R1.
       10T1. ADD 1 TO C-PAG
            MOVE C-PAG TO PAG-R1
            WRITE RENG FROM R00 
            WRITE RENG FROM R00 
            WRITE RENG FROM R00 
            WRITE RENG FROM R00 
            WRITE RENG FROM R1 BEFORE 0
            WRITE RENG FROM R1 BEFORE 1
            WRITE RENG FROM R2 BEFORE 0
            WRITE RENG FROM R2 BEFORE 1
            WRITE RENG FROM R0 BEFORE 0
            WRITE RENG FROM R0 BEFORE 1
            WRITE RENG FROM R3 BEFORE 0
            WRITE RENG FROM R3 BEFORE 1
            WRITE RENG FROM R0 BEFORE 0
            WRITE RENG FROM R0 BEFORE 1
            MOVE 6 TO C-LIN.
       11T1. EXIT.

       RUT-RESP SECTION.
       1R.
       2R. ACCEPT RESP LINE 24 POSITION 45 PROMPT ECHO TAB NO BEEP.
           IF NOT (RESP = "S" OR "s" OR "N" OR "n" ) GO 2R. 
       3R. EXIT.
   
       R99-ERROR SECTION.
       1E. DISPLAY SPACES LINE 01 POSITION 01 ERASE EOS.
           DISPLAY "ERROR DE ARCHIVOS" LINE 05 POSITION 20.
           DISPLAY " FILE STATUS INDEXADO: " LINE 10 POSITION 20
           DISPLAY FSI LINE 10 POSITION 42 REVERSE.
           PERFORM RUT-CTROL.
           CLOSE SOCIOS LISTA.
       
       RUT-CTROL SECTION.
       1C. MOVE 0 TO I.
       2C. ADD  1 TO I 
           IF I < 100000 GO 2C.
       3C. EXIT.


       RUT-PLAN SECTION.
       0. MOVE ZEROS TO S S2.
       1. IF CAT = 1 GO 10.
       2. IF CAT = 2 GO 9.
       3. IF CAT = 3 GO 8.
       4. IF CAT = 4 GO 6.
       5. GO 7.
       6. ADD 1 TO CONT-4
           ADD 1 TO ACUM.
       7. GO 11.
       8. ADD 1 TO CONT-3
           ADD 1 TO ACUM
           GO 11.
       9. ADD 1 TO CONT-2 
           ADD 1 TO ACUM
           GO 11.
       10. ADD 1 TO CONT-1 
           ADD 1 TO ACUM.
       11. EXIT.


       RUT-CV SECTION.
       1CV. DISPLAY "                              " LINE 24 
                 POSITION 1 REVERSE
            DISPLAY "<C>ONTINUA O VUELVE AL <M>ENU" LINE 24
               POSITION 3 REVERSE
            DISPLAY "                                     " 
               LINE 24 POSITION 0 REVERSE.
       2CV. ACCEPT CV LINE 24 POSITION 44 PROMPT ECHO TAB NO BEEP.
            IF NOT (CV = "m" OR "M" OR "C" OR "c" ) GO 2CV. 
       3CV. EXIT.


      