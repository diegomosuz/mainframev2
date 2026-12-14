       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG2C0610.                                            00000020
      *===============================================================  00000030
      *Consultar cantidad de paquetes activos                           00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE PQGTMEM END-EXEC.                               00000120
       EXEC SQL INCLUDE PQTCMEM END-EXEC.                               00000130
       01 WS-COUNT PIC S9(9) COMP.                                      00000140
       LINKAGE SECTION.                                                 00000150
       01 DFHCOMMAREA.                                                  00000160
          COPY ACNC001.                                                 00000170
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000180
           MOVE '000000' TO CX-RESULT                                   00000190
           EXEC SQL                                                     00000200
             SELECT COUNT(*) INTO :WS-COUNT FROM SYNTH.PQ_MEMBER        00000210
             WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A'                 00000220
           END-EXEC                                                     00000230
           EVALUATE SQLCODE                                             00000240
             WHEN ZERO CONTINUE                                         00000250
             WHEN 100                                                   00000260
               MOVE 'AC0008' TO CX-RESULT                               00000270
             WHEN OTHER                                                 00000280
               MOVE 'AC0007' TO CX-RESULT                               00000290
           END-EVALUATE                                                 00000300
           IF CX-RESULT = '000000'                                      00000310
               MOVE WS-COUNT TO CX-AMOUNT                               00000320
           END-IF                                                       00000330
           GOBACK.                                                      00000340
