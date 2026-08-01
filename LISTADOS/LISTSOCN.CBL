       IDENTIFICATION DIVISION.
       PROGRAM-ID. LISTSOCN.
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
                  ALTERNATE RECORD KEY PLAN WITH DUPLICATES
                  ALTERNATE RECORD KEY COBR WITH DUPLICATES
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
       01  DESDE        	PIC 9(5).
       01  HASTA        	PIC 9(5).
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
       01  CONT-A               PIC 9(4).
       01  CONT-B               PIC 9(4).
       01  CONT-C               PIC 9(4).
       01  CONT-D               PIC 9(4).
       01  CONT-E               PIC 9(4).
       01  CONT-A1              PIC 9(4).
       01  CONT-B1              PIC 9(4).
       01  CONT-C1              PIC 9(4).
       01  CONT-D1              PIC 9(4).
       01  CONT-E1              PIC 9(4).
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
           02 FILLER PIC X(25) VALUE SPACES.
           02 FILLER PIC X(22) VALUE "Socios del Servicio de".
           02 FILLER PIC X(11) VALUE " Ambulancia".
           02 FILLER PIC X(13) VALUE SPACES.
           02 FILLER PIC X VALUE "-".
           02 FILLER PIC X(13) VALUE SPACES.
           02 FILLER PIC X(16) VALUE "Listado Num‚rico".
       01  R3.
           02 FILLER PIC X(4) VALUE "NRO.".
           02 FILLER PIC X(2) VALUE SPACES.
           02 FILLER PIC X(14) VALUE "NOMBRE TITULAR".
           02 FILLER PIC X(16) VALUE SPACES.
           02 FILLER PIC X(9) VALUE "DOMICILIO".
           02 FILLER PIC X(16) VALUE SPACES.
           02 FILLER PIC X(9) VALUE "LOCALIDAD".
           02 FILLER PIC X(10) VALUE SPACES.
           02 FILLER PIC X(4) VALUE "PLAN".
           02 FILLER PIC X(3) VALUE SPACES.
           02 FILLER PIC X(4) VALUE "CONY".
           02 FILLER PIC X(3) VALUE SPACES.
           02 FILLER PIC X(5) VALUE "HIJOS".
           02 FILLER PIC X(3) VALUE SPACES.
           02 FILLER PIC X(4) VALUE "EDAD".
           02 FILLER PIC X(3) VALUE SPACES.
           02 FILLER PIC X(5) VALUE "MAYOR".
           02 FILLER PIC X(3) VALUE SPACES.
           02 FILLER PIC X(8) VALUE "COBRADOR".
       01  R4.  
           02 NRO-R4 PIC 9999.
           02 FILLER PIC XX VALUE SPACES.
           02 NOM-R4 PIC X(30).
           02 DOM-R4 PIC X(25). 
           02 LOC-R4 PIC X(20).
           02 PLAN-R4 PIC XX.
           02 FILLER PIC X(5) VALUE SPACES.
           02 CONY-R4 PIC 9.
           02 FILLER PIC X(6) VALUE SPACES.
           02 HIJ-R4 PIC 99.
           02 FILLER PIC X(24) VALUE SPACES.
           02 COB-R4 PIC 99.
       01  R41.  
           02 FILLER PIC X(6) VALUE SPACES.
           02 NOM-R41 PIC X(30).
           02 FILLER PIC X(68) VALUE SPACES.
           02 EDAD-R41 PIC 99.
           02 FILLER PIC X(5) VALUE SPACES.
           02 MAYOR-R41 PIC X.
       01  R42.  
           02 FILLER PIC X(5) VALUE "HIJOS".
       01  R43.  
           02 FILLER PIC X(6) VALUE SPACES.
           02 NOM-R43 PIC X(30).
       01  R44.  
           02 FILLER PIC X(8) VALUE "CONYUGUE".
       01  R5.
           02 FILLER PIC X(20) VALUE SPACES.
       01  R6.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan A:  ".
           02 CONTA-R6 PIC 9(4).
           02 FILLER PIC X(31) VALUE "    -  Jubilado con Servicio de".
           02 FILLER PIC X(11) VALUE " Enfermer¡a". 
       01  R7.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan B:  ".
           02 CONTB-R7 PIC 9(4).
           02 FILLER PIC X(30) VALUE "    -  Matrimonio de Jubilados".
           02 FILLER PIC X(27) VALUE " con Servicio de Enfermer¡a". 
       01  R8.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan C:  ".
           02 CONTC-R8 PIC 9(4).
           02 FILLER PIC X(28) VALUE "    -  Mayor con Servicio de".
           02 FILLER PIC X(11) VALUE " Enfermer¡a". 
       01  R9.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan D:  ".
           02 CONTD-R9 PIC 9(4).
           02 FILLER PIC X(28) VALUE "    -  Matrimonio de Mayores".
           02 FILLER PIC X(27) VALUE " con Servicio de Enfermer¡a". 
       01  R10.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan E:  ".
           02 CONTE-R10 PIC 9(4).
           02 FILLER PIC X(21) VALUE "    -  Grupo Familiar".
           02 FILLER PIC X(27) VALUE " con Servicio de Enfermer¡a". 
       01  R11.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan A*: ".
           02 CONTA1-R11 PIC 9(4).
           02 FILLER PIC X(15) VALUE "    -  Jubilado".
       01  R12.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan B*: ".
           02 CONTB1-R12 PIC 9(4).
           02 FILLER PIC X(30) VALUE "    -  Matrimonio de Jubilados".
       01  R13.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan C*: ".
           02 CONTC1-R13 PIC 9(4).
           02 FILLER PIC X(12) VALUE "    -  Mayor".
       01  R14.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan D*: ".
           02 CONTD1-R14 PIC 9(4).
           02 FILLER PIC X(28) VALUE "    -  Matrimonio de Mayores".
       01  R15.
           02 FILLER PIC X(25) VALUE "Total de Socios Plan E*: ".
           02 CONTE1-R15 PIC 9(4).
           02 FILLER PIC X(21) VALUE "    -  Grupo Familiar".
       01  R16.
           02 FILLER PIC X(25) VALUE "Total General de Socios: ".
           02 ACUM-R16 PIC 9(5).
       PROCEDURE DIVISION.
       DECLARATIVES.
       00 SECTION.
           USE AFTER STANDARD ERROR PROCEDURE ON SOCIOS.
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
                LINE 02 POSITION 7
            DISPLAY "- Listado Num‚rico de Socios " LINE 2 POSITION 0.
       2DH. DISPLAY "INGRESE RANGO A LISTAR" LINE 7 POSITION 29.
       3DH. DISPLAY "N£mero Desde - Hasta " LINE 12 POSITION 05
            DISPLAY "..... al ....." LINE 12 POSITION 35    
            ACCEPT DESDE LINE 12 POSITION 35 PROMPT ECHO TAB NO BEEP
            ACCEPT HASTA LINE 12 POSITION 44 PROMPT ECHO TAB NO BEEP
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
       0IN. MOVE ZEROS TO CONT-A CONT-B CONT-C CONT-D CONT-E ACUM
            MOVE ZEROS TO CONT-A1 CONT-B1 CONT-C1 CONT-D1 CONT-E1
            MOVE DESDE TO NRO
            MOVE ZEROS TO C-PAG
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
            GO 9IN. 
       2IN. READ SOCIOS NEXT.
            IF FSI NOT = "00" AND "02" PERFORM R99-ERROR STOP RUN.
       4IN. PERFORM RUT-SALTO
            MOVE NRO TO NRO-R4
            MOVE NOMB TO NOM-R4
            MOVE DOM TO DOM-R4
            MOVE LOC TO LOC-R4 
            MOVE PLAN TO PLAN-R4
            MOVE COBR TO COB-R4
            PERFORM RUT-PLAN
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            WRITE RENG FROM R4
            WRITE RENG FROM R4 BEFORE 0.
       5IN. IF S2 = 1 PERFORM RUT-CONYU.
       6IN. IF S = 1 PERFORM RUT-HIJOS.
       7IN. READ SOCIOS NEXT.
            IF FSI NOT = "00" AND "10" AND "02" PERFORM R99-ERROR 
               STOP RUN.
            IF FSI NOT = "10" AND NRO NOT > HASTA GO 4IN.
       8IN. ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-A TO CONTA-R6
            WRITE RENG FROM R00
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            WRITE RENG FROM R5
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            WRITE RENG FROM R6
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-B TO CONTB-R7
            WRITE RENG FROM R7
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-C TO CONTC-R8
            WRITE RENG FROM R8
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-D TO CONTD-R9
            WRITE RENG FROM R9
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-E TO CONTE-R10
            WRITE RENG FROM R10
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-A1 TO CONTA1-R11
            WRITE RENG FROM R11
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-B1 TO CONTB1-R12
            WRITE RENG FROM R12
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-C1 TO CONTC1-R13
            WRITE RENG FROM R13
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-D1 TO CONTD1-R14
            WRITE RENG FROM R14
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            MOVE CONT-E1 TO CONTE1-R15
            WRITE RENG FROM R15.
            ADD 2 TO C-LIN
            PERFORM RUT-SALTO
            MOVE ACUM TO ACUM-R16
            WRITE RENG FROM R5.
            WRITE RENG FROM R16.
       9IN. EXIT.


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
       1. IF PLAN = "A" GO 30.
       2. IF PLAN = "A*" GO 28.
       3. IF PLAN = "B" GO 26.
       4. IF PLAN = "B*" GO 24.
       5. IF PLAN = "C" GO 22.
       6. IF PLAN = "C*" GO 20.
       7. IF PLAN = "D" GO 18.
       8. IF PLAN = "D*" GO 16.
       9. IF PLAN = "E" GO 14.
       10. IF PLAN = "E*" GO 12.
       11. GO 13. 
       12. ADD 1 TO CONT-E1 
           ADD 1 TO ACUM
           MOVE CANT TO HIJ-R4
           PERFORM RUT-CONY
           MOVE 1 TO S.
       13. GO 15.
       14. ADD 1 TO CONT-E 
           ADD 1 TO ACUM
           MOVE CANT TO HIJ-R4
           PERFORM RUT-CONY
           MOVE 1 TO S.
       15. GO 17.
       16. ADD 1 TO CONT-D1 
           ADD 1 TO ACUM
           MOVE ZEROS TO HIJ-R4
           PERFORM RUT-CONY.
       17. GO 19.
       18. ADD 1 TO CONT-D
           ADD 1 TO ACUM
           MOVE ZEROS TO HIJ-R4
           PERFORM RUT-CONY.
       19. GO 21.
       20. ADD 1 TO CONT-C1 
           ADD 1 TO ACUM
           MOVE ZEROS TO HIJ-R4
           PERFORM RUT-CONY.
       21. GO 23.
       22. ADD 1 TO CONT-C 
           ADD 1 TO ACUM
           MOVE ZEROS TO HIJ-R4
           PERFORM RUT-CONY. 
       23. GO 25.
       24. ADD 1 TO CONT-B1 
           ADD 1 TO ACUM
           MOVE ZEROS TO HIJ-R4
           PERFORM RUT-CONY.
       25. GO 27.
       26. ADD 1 TO CONT-B 
           ADD 1 TO ACUM
           MOVE ZEROS TO HIJ-R4
           PERFORM RUT-CONY.
       27. GO 29.
       28. ADD 1 TO CONT-A1 
           ADD 1 TO ACUM
           PERFORM RUT-CONY
           MOVE ZEROS TO HIJ-R4.
       29. GO 31.
       30. ADD 1 TO CONT-A 
           ADD 1 TO ACUM
           PERFORM RUT-CONY
           MOVE ZEROS TO HIJ-R4.
       31. EXIT.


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


       RUT-CONY SECTION.
       1C. IF CONY = SPACES GO 3C.
       2C. MOVE 1 TO CONY-R4 S2
           GO 4C.
       3C. MOVE ZEROS TO CONY-R4.
       4C. EXIT.

       RUT-HIJOS SECTION.
       1H. MOVE CANT TO CONT
           MOVE ZEROS TO CANT.
           ADD 1 TO C-LIN
           PERFORM RUT-SALTO
           WRITE RENG FROM R42. 
       2H. ADD 1 TO CANT 
           MOVE HIJO(CANT) TO NOM-R41
           PERFORM RUT-EDAD
           ADD 1 TO C-LIN
           PERFORM RUT-SALTO
           WRITE RENG FROM R41
           IF CANT < CONT GO 2H.
       3H. EXIT.

       RUT-EDAD SECTION.
       1E. MOVE DD(CANT) TO DIAW
           MOVE MM(CANT) TO MESW
           MOVE AA(CANT) TO ANIOW.
       2E. ACCEPT FECHA FROM DATE
           MOVE FECHAW TO FECHAW1
           SUBTRACT FECHAW1 FROM FECHA GIVING TOT
           COMPUTE TOT = TOT / 10000.
       3E. IF TOT > 18 OR = 18 GO 5E.
       4E. MOVE TOT TO EDAD-R41
           MOVE " " TO MAYOR-R41.
           GO 6E.
       5E. MOVE TOT TO EDAD-R41
           MOVE "*" TO MAYOR-R41.
       6E. EXIT.

       RUT-CONYU SECTION.
       1CO. MOVE CONY TO NOM-R43
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            WRITE RENG FROM R44 
            ADD 1 TO C-LIN
            PERFORM RUT-SALTO
            WRITE RENG FROM R43.
       2CO. EXIT.