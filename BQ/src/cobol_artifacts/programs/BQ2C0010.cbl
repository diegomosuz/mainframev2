       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BQ2C0010.                                            00000020
      *===============================================================  00000030
      *Validar bloqueos y avisos activos para OPS                       00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BQGTAVI END-EXEC.                               00000120
       EXEC SQL INCLUDE BQTCAVI END-EXEC.                               00000130
       01 WS-COUNT PIC S9(9) COMP.                                      00000140
       LINKAGE SECTION.                                                 00000150
       01 DFHCOMMAREA.                                                  00000160
          COPY ARNC0200.                                                00000170
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000180
           MOVE '000000' TO OP-RESULT                                   00000190
           EXEC SQL                                                     00000200
             SELECT COUNT(*) INTO :WS-COUNT                             00000210
             FROM SYNTH.BQ_NOTICE WHERE ACCOUNT_ID = :OP-ACCOUNT        00000220
             AND STATE = 'A' AND EXPIRY >= CURRENT DATE                 00000230
             AND KIND IN ('B','C')                                      00000240
           END-EXEC                                                     00000250
           IF SQLCODE NOT = ZERO                                        00000260
               MOVE 'BQ0002' TO OP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           IF WS-COUNT > ZERO                                           00000300
               MOVE 'BQ0001' TO OP-RESULT                               00000310
           END-IF.                                                      00000320
           GOBACK.                                                      00000330
