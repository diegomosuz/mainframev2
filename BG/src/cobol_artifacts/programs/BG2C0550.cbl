       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG2C0550.                                            00000020
      *===============================================================  00000030
      *Consultar datos auxiliares de alta                               00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BGGTGRC END-EXEC.                               00000120
       EXEC SQL INCLUDE BGTCGRC END-EXEC.                               00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ACNC001.                                                 00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO CX-RESULT                                   00000180
           EXEC SQL                                                     00000190
             SELECT CUSTOMER_ID,STATE INTO :CX-CUSTOMER,:CX-STATE       00000200
             FROM SYNTH.BGDTGRC WHERE ACCOUNT_ID=:CX-ACCOUNT            00000210
           END-EXEC                                                     00000220
           EVALUATE SQLCODE                                             00000230
             WHEN ZERO CONTINUE                                         00000240
             WHEN 100                                                   00000250
               MOVE 'AC0008' TO CX-RESULT                               00000260
             WHEN OTHER                                                 00000270
               MOVE 'AC0007' TO CX-RESULT                               00000280
           END-EVALUATE                                                 00000290
           GOBACK.                                                      00000300
