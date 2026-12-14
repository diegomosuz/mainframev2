       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG2C0470.                                            00000020
      *===============================================================  00000030
      *Consultar fecha de apertura y estado                             00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BGACCOUN END-EXEC.                              00000120
       LINKAGE SECTION.                                                 00000130
       01 DFHCOMMAREA.                                                  00000140
          COPY ACNC001.                                                 00000150
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000160
           MOVE '000000' TO CX-RESULT                                   00000170
           EXEC SQL                                                     00000180
             SELECT OPEN_DATE,STATE INTO :CX-DATE,:CX-STATE             00000190
             FROM SYNTH.BG_ACCOUNT WHERE ACCOUNT_ID=:CX-ACCOUNT         00000200
           END-EXEC                                                     00000210
           EVALUATE SQLCODE                                             00000220
             WHEN ZERO CONTINUE                                         00000230
             WHEN 100                                                   00000240
               MOVE 'AC0008' TO CX-RESULT                               00000250
             WHEN OTHER                                                 00000260
               MOVE 'AC0007' TO CX-RESULT                               00000270
           END-EVALUATE                                                 00000280
           GOBACK.                                                      00000290
