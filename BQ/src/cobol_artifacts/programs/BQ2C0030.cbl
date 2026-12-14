       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BQ2C0030.                                            00000020
      *===============================================================  00000030
      *Registrar cheque o anular cheque emitido                         00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BQGTCHQ END-EXEC.                               00000120
       EXEC SQL INCLUDE BQTCCHQ END-EXEC.                               00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0200.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO OP-RESULT                                   00000180
           EVALUATE OP-ACTION                                           00000190
             WHEN 'A'                                                   00000200
           EXEC SQL                                                     00000210
             INSERT INTO SYNTH.BQ_CHEQUE                                00000220
             VALUES (:OP-ACCOUNT,:OP-REF,'E',CURRENT DATE)              00000230
           END-EXEC                                                     00000240
           IF SQLCODE NOT = ZERO                                        00000250
               MOVE 'BQ0004' TO OP-RESULT                               00000260
               GOBACK                                                   00000270
           END-IF                                                       00000280
             WHEN 'B'                                                   00000290
           EXEC SQL                                                     00000300
             UPDATE SYNTH.BQ_CHEQUE SET STATE='X'                       00000310
             WHERE ACCOUNT_ID=:OP-ACCOUNT AND CHEQUE_ID=:OP-REF         00000320
             AND STATE='E'                                              00000330
           END-EXEC                                                     00000340
           IF SQLCODE NOT = ZERO                                        00000350
               MOVE 'BQ0004' TO OP-RESULT                               00000360
               GOBACK                                                   00000370
           END-IF                                                       00000380
             WHEN OTHER                                                 00000390
               MOVE 'BQ0003' TO OP-RESULT                               00000400
           END-EVALUATE.                                                00000410
           GOBACK.                                                      00000420
