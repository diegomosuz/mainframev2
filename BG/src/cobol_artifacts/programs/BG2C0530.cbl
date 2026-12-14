       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG2C0530.                                            00000020
      *===============================================================  00000030
      *Contar cotitulares activos                                       00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BGOWNER END-EXEC.                               00000120
       01 WS-COUNT PIC S9(9) COMP.                                      00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ACNC001.                                                 00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO CX-RESULT                                   00000180
           EXEC SQL                                                     00000190
             SELECT COUNT(*) INTO :WS-COUNT FROM SYNTH.BG_OWNER         00000200
             WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A'                 00000210
           END-EXEC                                                     00000220
           EVALUATE SQLCODE                                             00000230
             WHEN ZERO CONTINUE                                         00000240
             WHEN 100                                                   00000250
               MOVE 'AC0008' TO CX-RESULT                               00000260
             WHEN OTHER                                                 00000270
               MOVE 'AC0007' TO CX-RESULT                               00000280
           END-EVALUATE                                                 00000290
           IF CX-RESULT = '000000'                                      00000300
               MOVE WS-COUNT TO CX-AMOUNT                               00000310
           END-IF                                                       00000320
           GOBACK.                                                      00000330
