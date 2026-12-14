       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG2C0570.                                            00000020
      *===============================================================  00000030
      *Contar avisos activos de chequeras                               00000040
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
          COPY ACNC001.                                                 00000170
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000180
           MOVE '000000' TO CX-RESULT                                   00000190
           EXEC SQL                                                     00000200
             SELECT COUNT(*) INTO :WS-COUNT FROM SYNTH.BQ_NOTICE        00000210
             WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A'                 00000220
             AND EXPIRY>=CURRENT DATE                                   00000230
           END-EXEC                                                     00000240
           EVALUATE SQLCODE                                             00000250
             WHEN ZERO CONTINUE                                         00000260
             WHEN 100                                                   00000270
               MOVE 'AC0008' TO CX-RESULT                               00000280
             WHEN OTHER                                                 00000290
               MOVE 'AC0007' TO CX-RESULT                               00000300
           END-EVALUATE                                                 00000310
           IF CX-RESULT = '000000'                                      00000320
               MOVE WS-COUNT TO CX-AMOUNT                               00000330
           END-IF                                                       00000340
           GOBACK.                                                      00000350
