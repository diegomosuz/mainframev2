       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BL2C0010.                                            00000020
      *===============================================================  00000030
      *Validar codigo, signo, importe y vigencia de OPS                 00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BLGTCOP END-EXEC.                               00000120
       EXEC SQL INCLUDE BLTCCOP END-EXEC.                               00000130
       01 WS-MIN PIC S9(13)V99 COMP-3.                                  00000140
       01 WS-MAX PIC S9(13)V99 COMP-3.                                  00000150
       LINKAGE SECTION.                                                 00000160
       01 DFHCOMMAREA.                                                  00000170
          COPY ARNC0200.                                                00000180
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000190
           MOVE '000000' TO OP-RESULT                                   00000200
           EXEC SQL                                                     00000210
             SELECT KIND, MIN_AMOUNT, MAX_AMOUNT                        00000220
             INTO :OP-VALUE, :WS-MIN, :WS-MAX                           00000230
             FROM SYNTH.BL_OPCODE                                       00000240
             WHERE CODE = :OP-CODE AND STATE = 'A'                      00000250
           END-EXEC                                                     00000260
           EVALUATE SQLCODE                                             00000270
             WHEN ZERO CONTINUE                                         00000280
             WHEN 100                                                   00000290
               MOVE 'BL0001' TO OP-RESULT                               00000300
               GOBACK                                                   00000310
             WHEN OTHER                                                 00000320
               MOVE 'BL0002' TO OP-RESULT                               00000330
               GOBACK                                                   00000340
           END-EVALUATE                                                 00000350
           IF OP-AMOUNT < WS-MIN OR OP-AMOUNT > WS-MAX                  00000360
               MOVE 'BL0003' TO OP-RESULT                               00000370
           END-IF.                                                      00000380
           GOBACK.                                                      00000390
