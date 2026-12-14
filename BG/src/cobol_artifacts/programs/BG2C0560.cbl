       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG2C0560.                                            00000020
      *===============================================================  00000030
      *Consultar comisiones del producto                                00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE ASPRODUC END-EXEC.                              00000120
       LINKAGE SECTION.                                                 00000130
       01 DFHCOMMAREA.                                                  00000140
          COPY ACNC001.                                                 00000150
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000160
           MOVE '000000' TO CX-RESULT                                   00000170
           EXEC SQL                                                     00000180
             SELECT FEE INTO :CX-AMOUNT FROM SYNTH.AS_PRODUCT           00000190
             WHERE PRODUCT_ID=:CX-PRODUCT AND CURRENCY=:CX-CURRENCY     00000200
             AND STATE='A'                                              00000210
           END-EXEC                                                     00000220
           EVALUATE SQLCODE                                             00000230
             WHEN ZERO CONTINUE                                         00000240
             WHEN 100                                                   00000250
               MOVE 'AC0008' TO CX-RESULT                               00000260
             WHEN OTHER                                                 00000270
               MOVE 'AC0007' TO CX-RESULT                               00000280
           END-EVALUATE                                                 00000290
           GOBACK.                                                      00000300
