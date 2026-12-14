       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BX2C0010.                                            00000020
      *===============================================================  00000030
      *Alta de incidencia y resolucion manual                           00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BXGTINC END-EXEC.                               00000120
       EXEC SQL INCLUDE BXTCINC END-EXEC.                               00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0200.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           EVALUATE OP-ACTION                                           00000180
             WHEN 'A'                                                   00000190
           EXEC SQL                                                     00000200
             INSERT INTO SYNTH.BX_INCIDENT                              00000210
             VALUES (:OP-REF,:OP-ACCOUNT,:OP-RESULT,'P',                00000220
             CURRENT DATE)                                              00000230
           END-EXEC                                                     00000240
               IF SQLCODE = ZERO OR SQLCODE = -803                      00000250
                   MOVE '000000' TO OP-RESULT                           00000260
               ELSE                                                     00000270
                   MOVE 'BX0002' TO OP-RESULT                           00000280
               END-IF                                                   00000290
             WHEN 'C'                                                   00000300
           EXEC SQL                                                     00000310
             UPDATE SYNTH.BX_INCIDENT SET STATE='C'                     00000320
             WHERE REF_ID=:OP-REF AND STATE='P'                         00000330
           END-EXEC                                                     00000340
           IF SQLCODE NOT = ZERO                                        00000350
               MOVE 'BX0002' TO OP-RESULT                               00000360
               GOBACK                                                   00000370
           END-IF                                                       00000380
           MOVE '000000' TO OP-RESULT                                   00000390
             WHEN OTHER                                                 00000400
               MOVE 'BX0003' TO OP-RESULT                               00000410
           END-EVALUATE.                                                00000420
           GOBACK.                                                      00000430
