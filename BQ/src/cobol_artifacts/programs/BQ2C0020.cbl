       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BQ2C0020.                                            00000020
      *===============================================================  00000030
      *Alta o levantamiento de bloqueo/aviso                            00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BQGTAVI END-EXEC.                               00000120
       EXEC SQL INCLUDE BQTCAVI END-EXEC.                               00000130
       01 WS-KIND PIC X.                                                00000140
       LINKAGE SECTION.                                                 00000150
       01 DFHCOMMAREA.                                                  00000160
          COPY ARNC0200.                                                00000170
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000180
           MOVE '000000' TO OP-RESULT                                   00000190
           EVALUATE OP-ACTION                                           00000200
             WHEN 'A'                                                   00000210
               MOVE OP-VALUE(1:1) TO WS-KIND                            00000220
               IF WS-KIND NOT = 'B' AND WS-KIND NOT = 'C'               00000230
                   MOVE 'BQ0003' TO OP-RESULT GOBACK                    00000240
               END-IF                                                   00000250
           EXEC SQL                                                     00000260
             INSERT INTO SYNTH.BQ_NOTICE                                00000270
             VALUES (:OP-ACCOUNT,:OP-REF,:WS-KIND,'A',:OP-DATE)         00000280
           END-EXEC                                                     00000290
           IF SQLCODE NOT = ZERO                                        00000300
               MOVE 'BQ0002' TO OP-RESULT                               00000310
               GOBACK                                                   00000320
           END-IF                                                       00000330
             WHEN 'B'                                                   00000340
           EXEC SQL                                                     00000350
             UPDATE SYNTH.BQ_NOTICE SET STATE = 'I'                     00000360
             WHERE ACCOUNT_ID = :OP-ACCOUNT                             00000370
             AND NOTICE_ID = :OP-REF AND STATE = 'A'                    00000380
           END-EXEC                                                     00000390
           IF SQLCODE NOT = ZERO                                        00000400
               MOVE 'BQ0002' TO OP-RESULT                               00000410
               GOBACK                                                   00000420
           END-IF                                                       00000430
             WHEN OTHER                                                 00000440
               MOVE 'BQ0003' TO OP-RESULT                               00000450
           END-EVALUATE.                                                00000460
           GOBACK.                                                      00000470
