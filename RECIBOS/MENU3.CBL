       IDENTIFICATION DIVISION.
       PROGRAM-ID. MENU3.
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
           SELECT PLANES ASSIGN TO RANDOM "A0000002.DAT"
                  ORGANIZATION INDEXED
                  ACCESS DYNAMIC
                  RECORD KEY NRO-P
                  ALTERNATE RECORD KEY PLAN-P 
                  FILE STATUS FSI.
           SELECT LISTA ASSIGN TO PRINT "PRINTER".
       DATA DIVISION.
       FILE SECTION.
           COPY "L0000001".
           COPY "L0000002".
       FD  LISTA LABEL RECORD IS OMITTED.
       01  RENG PIC X(132).     
       WORKING-STORAGE SECTION.
       01  FSI			PIC XX.
       01  OPC			PIC 9.
       01  RESP			PIC X.
       01  I			PIC 9(6).
       01  LIN			PIC 99. 
       01  LIN1 		PIC 99. 
       01  DESDE        	PIC 9(5).
       01  HASTA        	PIC 9(5).
       01  S2                   PIC 9.
       01  S3                   PIC 9.
       01  S                    PIC 9.
       01  C-LIN	        PIC 99.
       01  C-PAG                PIC 99.
       01  CONT-A               PIC 9(4).
       01  CONT-B               PIC 9(4).
       01  CONT-A1              PIC 9(4).
       01  CONT-B1              PIC 9(4).
       01  ACUM                 PIC 9(5).
       01  ACUM1                PIC 9(9)V99.
       01  CV                   PIC X.
       01  FECHAW.
           02 ANIOW             PIC 99.
           02 MESW              PIC 99.
           02 DIAW              PIC 99.     
       01  FECHA                PIC 9(6).
       01  FECHAW1              PIC 9(6).
       01  CONT                 PIC 99.
       01  TOT                  PIC 9(6).
       01  MES                  PIC X(10).
       01  ANO                  PIC X(4).
       01  SENAL                PIC 99.
       01  NRO-CW               PIC 99.
       01  S-CW                 PIC 9.
       01  R00.
           02 FILLER PIC X(30) VALUE "______________________________".
           02 FILLER PIC X(30) VALUE "______________________________".
           02 FILLER PIC X(20) VALUE "____________________".
       01  R0.
           02 FILLER PIC X(30) VALUE SPACES.
       01  R1.
           02 FILLER PIC X(3) VALUE SPACES.
           02 FILLER PIC X(27) VALUE "CUERPO BOMBEROS VOLUNTARIOS".
           02 FILLER PIC X(13) VALUE SPACES.
           02 FILLER PIC X(27) VALUE "CUERPO BOMBEROS VOLUNTARIOS".
       01  R2.
           02 FILLER PIC X(11) VALUE SPACES.
           02 FILLER PIC X(13) VALUE "DE SAN CARLOS".
           02 FILLER PIC X(26) VALUE SPACES.
           02 FILLER PIC X(13) VALUE "DE SAN CARLOS".
       01  R3.
           02 FILLER PIC X(4) VALUE "Nro:".
           02 FILLER PIC X VALUE SPACES.
           02 NRO-R3 PIC 9(4).
           02 FILLER PIC X(31) VALUE SPACES.
           02 FILLER PIC X(4) VALUE "Nro:".
           02 NRO-R31 PIC 9(4).
       01  R31.
           02 FILLER PIC X(6) VALUE "Nomb: ". 
           02 NOMB-R3 PIC X(30).
           02 FILLER PIC X(4) VALUE SPACES.
           02 FILLER PIC X(6) VALUE "Nomb: ". 
           02 NOMB-R31 PIC X(30).
       01  R4.
           02 FILLER PIC X(5) VALUE "Dom: ".
           02 DOM-R4 PIC X(25).
           02 FILLER PIC X(10) VALUE SPACES.
           02 FILLER PIC X(5) VALUE "Dom: ".
           02 DOM-R41 PIC X(25).
       01  R41.
           02 FILLER PIC X(5) VALUE "Loc: ".
           02 LOC-R4 PIC X(20).
           02 FILLER PIC X(15) VALUE SPACES.
           02 FILLER PIC X(5) VALUE "Loc: ".
           02 LOC-R41 PIC X(20).
       01  R5.
           02 FILLER PIC X(5) VALUE "Cat: ".
           02 FILLER PIC X VALUE "`".
           02 PLAN-R5 PIC 99.
           02 FILLER PIC X(6) VALUE "'     ".
           02 FILLER PIC X(9) VALUE "Importe: ".
           02 IMP-R5 PIC $Z9,99.
           02 FILLER PIC X(11) VALUE SPACES.
           02 FILLER PIC X(5) VALUE "Cat: ".
           02 FILLER PIC X VALUE "`".
           02 PLAN-R51 PIC 99.
           02 FILLER PIC X(6) VALUE "'     ".
           02 FILLER PIC X(9) VALUE "Importe: ".
           02 IMP-R51 PIC $Z9,99.
       01  R51.
           02 FILLER PIC X(5) VALUE SPACES.
           02 MES-R5 PIC X(10).
           02 FILLER PIC X(3) VALUE " - ".
           02 ANO-R5 PIC X(4).
           02 FILLER PIC X(24) VALUE SPACES.
           02 MES-R51 PIC X(10).
           02 FILLER PIC X(3) VALUE " - ".
           02 ANO-R51 PIC X(4).
       01  R6.
           02 FILLER PIC X(31) VALUE "Total de Socios Categor¡a 1 :  ".
           02 CONTA-R6 PIC 9(4).
       01  R7.
           02 FILLER PIC X(31) VALUE "Total de Socios Categor¡a 2 :  ".
           02 CONTB-R7 PIC 9(4).
       01  R16.
           02 FILLER PIC X(25) VALUE "Total General de Socios: ".
           02 ACUM-R16 PIC 9(5).
           02 FILLER PIC X(3) VALUE SPACES.
           02 FILLER PIC X(25) VALUE "Importe Total de Cuotas: ".
           02 ACUM-R1 PIC $ZZZ.ZZ9,99.
       01  R17.
           02 FILLER PIC X(23) VALUE SPACES.
           02 FILLER PIC X(20) VALUE "RECIBOS CUOTA SOCIOS". 
           02 FILLER PIC X(13) VALUE " COMERCIANTES".
       01  R18.
           02 FILLER PIC X(27) VALUE SPACES.
           02 FILLER PIC X(7) VALUE "FECHA: ".
           02 MES-R18 PIC X(10).
           02 FILLER PIC X(5) VALUE " -   ".    
           02 ANO-R18 PIC X(4).
       01  R20.
           02 FILLER PIC X(8) VALUE "RESUMEN:".
       01  R21.
           02 FILLER PIC X(8) VALUE "~~~~~~~~".
       PROCEDURE DIVISION.
       DECLARATIVES.
       00 SECTION.
           USE AFTER STANDARD ERROR PROCEDURE ON SOCIOS PLANES.
       END DECLARATIVES.
       02 SECTION.
       10. OPEN INPUT SOCIOS PLANES.
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
           OPEN OUTPUT LISTA.
           MOVE ZEROS TO DESDE HASTA S2 NRO-CW S-CW.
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
       40. CLOSE SOCIOS LISTA PLANES
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
           GO 10.
       50. CLOSE SOCIOS LISTA PLANES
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
                LINE 02 POSITION 9
            DISPLAY "- Impresi¢n de Recibos " LINE 2 POSITION 0.
       2DH. DISPLAY "INGRESE RANGO A LISTAR" LINE 7 POSITION 29.
       3DH. DISPLAY "Mes a Liquidar " LINE 10 POSITION 05
            DISPLAY ".........." LINE 10 POSITION 35    
            ACCEPT MES LINE 10 POSITION 35 PROMPT ECHO TAB
               NO BEEP, CONTROL "UPPER"
            MOVE MES TO MES-R5 MES-R51 MES-R18
            IF MES = SPACES GO 3DH.
       4DH. DISPLAY "A¤o a Liquidar " LINE 12 POSITION 05
            DISPLAY "...." LINE 12 POSITION 35    
            ACCEPT ANO LINE 12 POSITION 35 PROMPT ECHO TAB NO BEEP
            MOVE ANO TO ANO-R5 ANO-R51 ANO-R18
            IF ANO = SPACES GO 4DH.
       7DH. DISPLAY "N£mero Desde - Hasta " LINE 16 POSITION 05
            DISPLAY "..... al ....." LINE 16 POSITION 35    
            ACCEPT DESDE LINE 16 POSITION 35 PROMPT ECHO TAB NO BEEP
            ACCEPT HASTA LINE 16 POSITION 44 PROMPT ECHO TAB NO BEEP
            IF DESDE GREATER HASTA GO 7DH.
       8DH. DISPLAY " SON CORRECTOS LOS DATOS INGRESADOS <S/N>" LINE 24
               POSITION 1 REVERSE
            DISPLAY "                                       " 
               LINE 24 POSITION 0 REVERSE
            PERFORM RUT-RESP.
            IF RESP = "N" OR "n" GO 10DH.
       9DH. PERFORM RUT-IMP. 
       10DH. PERFORM RUT-CV.
            MOVE 1 TO S2    
            IF CV = "c" OR "C" GO 1DH.
       11DH. EXIT.

       RUT-IMP SECTION.
       0IN. MOVE ZEROS TO CONT-A CONT-B ACUM SENAL
            MOVE ZEROS TO CONT-A1 CONT-B1 ACUM1
            MOVE DESDE TO NRO
            START SOCIOS KEY NOT < NRO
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
            IF FSI NOT = "00" AND "10" AND "02" PERFORM R99-ERROR 
               STOP RUN.
            IF FSI NOT = "10" AND NRO NOT > HASTA GO 4IN.
       3IN. IF FSI = "10" OR NRO > HASTA GO 8IN.
       4IN. PERFORM RUT-COBR.
       5IN. READ SOCIOS NEXT.
            IF FSI NOT = "00" AND "10" AND "02" PERFORM R99-ERROR 
               STOP RUN.
            IF FSI NOT = "10" AND NRO NOT > HASTA GO 4IN.
       8IN. PERFORM RUT-COBR1. 
            MOVE 1 TO SENAL
            PERFORM RUT-SALTO 
            WRITE RENG FROM R17
            WRITE RENG FROM R18
            WRITE RENG FROM R0
            WRITE RENG FROM R20
            WRITE RENG FROM R21
            WRITE RENG FROM R0
            MOVE CONT-A TO CONTA-R6
            WRITE RENG FROM R6
            MOVE CONT-B TO CONTB-R7
            WRITE RENG FROM R7
            MOVE ACUM TO ACUM-R16
            MOVE ACUM1 TO ACUM-R1
            WRITE RENG FROM R0.
            WRITE RENG FROM R16.
       12IN. EXIT.


       RUT-SALTO SECTION.
       1S. IF C-LIN = 7 GO 10S.
       2S. IF SENAL = 1 GO 4S.
       3S. GO 11S.
       4S. IF C-LIN = 6 GO 8S.
       5S. PERFORM RUT-NRO1
           WRITE RENG FROM R00.
       6S. ADD 1 TO C-LIN
           WRITE RENG FROM R0     
           IF C-LIN NOT = 65 GO 6S.
       7S. GO 9S.
       8S. WRITE RENG FROM R00     
           WRITE RENG FROM R0     
           WRITE RENG FROM R0     
           WRITE RENG FROM R0.     
       9S. GO 11S.
       10S. WRITE RENG FROM R00
            WRITE RENG FROM R0
            WRITE RENG FROM R0
            WRITE RENG FROM R0
            WRITE RENG FROM R0           
            WRITE RENG FROM R0
            MOVE 1 TO C-LIN. 
       11S. EXIT.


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
           CLOSE SOCIOS LISTA PLANES.
       
       RUT-CTROL SECTION.
       1C. MOVE 0 TO I.
       2C. ADD  1 TO I 
           IF I < 100000 GO 2C.
       3C. EXIT.


       RUT-PLAN SECTION.
       0.  MOVE CAT TO PLAN-P
           START PLANES KEY NOT < PLAN-P
           READ PLANES NEXT
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
           MOVE ZEROS TO S S2.
       1. IF CAT = 1 GO 12.
       2. IF CAT = 2 GO 14.
       12. ADD 1 TO CONT-A 
           ADD 1 TO ACUM
           MOVE PLAN-P TO PLAN-R5
           ADD IMP-P TO ACUM1
           MOVE IMP-P TO IMP-R5.
       13. GO 15.
       14. ADD 1 TO CONT-B 
           ADD 1 TO ACUM
           MOVE PLAN-P TO PLAN-R5
           ADD IMP-P TO ACUM1
           MOVE IMP-P TO IMP-R5.
       15. EXIT.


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


       RUT-PLAN1 SECTION.
       0P. MOVE CAT TO PLAN-P
           START PLANES KEY NOT < PLAN-P
           READ PLANES NEXT
           IF FSI NOT = "00" PERFORM R99-ERROR STOP RUN.
           MOVE ZEROS TO S S2.
       1P. IF CAT = 1 GO 12P.
       2P. IF CAT = 2 GO 14P.
       12P. ADD 1 TO CONT-A 
            ADD 1 TO ACUM
            MOVE PLAN-P TO PLAN-R51
            ADD IMP-P TO ACUM1
            MOVE IMP-P TO IMP-R51.
       13P. GO 15P.
       14P. ADD 1 TO CONT-B 
            ADD 1 TO ACUM
            MOVE PLAN-P TO PLAN-R51
            ADD IMP-P TO ACUM1
            MOVE IMP-P TO IMP-R51.
       15P. EXIT.


       RUT-NRO1 SECTION.
       1N. IF C-LIN = 2 GO 15N.
       2N. IF C-LIN = 3 GO 13N.
       3N. IF C-LIN = 4 GO 11N.
       4N. IF C-LIN = 5 GO 9N.
       5N. IF C-LIN = 6 GO 7N.
       6N. MOVE 72 TO C-LIN.
             GO 8N.
       7N. MOVE 60 TO C-LIN.
       8N. GO 10N.
       9N. MOVE 48 TO C-LIN.
       10N. GO 12N.
       11N. MOVE 36 TO C-LIN.
       12N. GO 14N.
       13N. MOVE 24 TO C-LIN.
       14N. GO 16N.
       15N. MOVE 12 TO C-LIN.
       16N. EXIT.              


       RUT-COBR SECTION.
       1CB. 
       2CB. 
       3CB. IF S-CW = 0 GO 8CB.
       4CB. IF S-CW = 1 GO 6CB.
       5CB. GO 7CB.
       6CB. MOVE NRO TO NRO-R31
            MOVE NOMB TO NOMB-R31
            MOVE DOM TO DOM-R41
            MOVE LOC TO LOC-R41 
            PERFORM RUT-PLAN1
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            WRITE RENG FROM R00
            WRITE RENG FROM R0
            WRITE RENG FROM R1
            WRITE RENG FROM R1 BEFORE 0
            WRITE RENG FROM R2
            WRITE RENG FROM R2 BEFORE 0
            WRITE RENG FROM R3
            WRITE RENG FROM R31
            WRITE RENG FROM R4
            WRITE RENG FROM R41
            WRITE RENG FROM R5
            WRITE RENG FROM R5 BEFORE 0
            WRITE RENG FROM R0
            WRITE RENG FROM R51
            WRITE RENG FROM R51 BEFORE 0
            MOVE 0 TO S-CW.
       7CB. GO 9CB.
       8CB. PERFORM RUT-PLAN
            MOVE NRO TO NRO-R3
            MOVE NOMB TO NOMB-R3
            MOVE DOM TO DOM-R4
            MOVE LOC TO LOC-R4
            MOVE 1 TO S-CW. 
       9CB.    
       10CB. EXIT.


       RUT-COBR1 SECTION.
       1CB1. IF S-CW = 1 GO 3CB1.
       2CB1. GO 4CB1.
       3CB1. ADD 1 TO C-LIN
            MOVE ZEROS TO NRO-R31
            MOVE ZEROS TO IMP-R51
            MOVE "  " TO NOMB-R31 
            MOVE "  " TO DOM-R41 
            MOVE "  " TO LOC-R41
            MOVE "  " TO PLAN-R51 
            MOVE "  " TO MES-R51 
            PERFORM RUT-SALTO
            WRITE RENG FROM R00
            WRITE RENG FROM R0
            WRITE RENG FROM R1
            WRITE RENG FROM R1 BEFORE 0
            WRITE RENG FROM R2
            WRITE RENG FROM R2 BEFORE 0
            WRITE RENG FROM R3
            WRITE RENG FROM R31
            WRITE RENG FROM R4
            WRITE RENG FROM R41
            WRITE RENG FROM R5
            WRITE RENG FROM R5 BEFORE 0
            WRITE RENG FROM R0
            WRITE RENG FROM R51
            WRITE RENG FROM R51 BEFORE 0.
       4CB1. EXIT.