       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BE2C0020.                                            00000020
      *===============================================================  00000030
      *Consultar posicion de titulos                                    00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BEGTPOS END-EXEC.                               00000120
       EXEC SQL INCLUDE BETCPOS END-EXEC.                               00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0200.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO OP-RESULT                                   00000180
           EXEC SQL                                                     00000190
             SELECT QUANTITY, STATE INTO :OP-AMOUNT,:OP-STATE           00000200
             FROM SYNTH.BE_POSITION WHERE ACCOUNT_ID=:OP-ACCOUNT        00000210
             AND SECURITY_ID=:OP-CODE                                   00000220
           END-EXEC                                                     00000230
           EVALUATE SQLCODE                                             00000240
             WHEN ZERO CONTINUE                                         00000250
             WHEN 100                                                   00000260
               MOVE 'BE0002' TO OP-RESULT                               00000270
               GOBACK                                                   00000280
             WHEN OTHER                                                 00000290
               MOVE 'BE0001' TO OP-RESULT                               00000300
               GOBACK                                                   00000310
           END-EVALUATE                                                 00000320
           GOBACK.                                                      00000330
