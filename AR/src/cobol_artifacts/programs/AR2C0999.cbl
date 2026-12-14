       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AR2C0999.                                            00000020
      *===============================================================  00000030
      *Registro error controlado posterior al rollback                  00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE ARGTERR END-EXEC.                               00000120
       EXEC SQL INCLUDE ARTCERR END-EXEC.                               00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0200.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           EXEC SQL                                                     00000180
             INSERT INTO SYNTH.AR_ERROR                                 00000190
             VALUES (:OP-REF,:OP-USER,:OP-RESULT,CURRENT DATE)          00000200
           END-EXEC                                                     00000210
           IF SQLCODE = ZERO OR SQLCODE = -803                          00000220
               MOVE '000000' TO OP-RESULT                               00000230
           ELSE                                                         00000240
               MOVE 'AR0001' TO OP-RESULT                               00000250
           END-IF.                                                      00000260
           GOBACK.                                                      00000270
