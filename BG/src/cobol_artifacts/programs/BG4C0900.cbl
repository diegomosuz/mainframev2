       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG4C0900.                                            00000020
      *===============================================================  00000030
      *Consulta de parametria de carga                                  00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE BGGTPOL END-EXEC.                               00000120
       EXEC SQL INCLUDE BGTCPOL END-EXEC.                               00000130
       01 WS-MIN PIC S9(13)V99 COMP-3.                                  00000140
       01 WS-MAX PIC S9(13)V99 COMP-3.                                  00000150
       LINKAGE SECTION.                                                 00000160
       01 DFHCOMMAREA.                                                  00000170
          COPY ARNC0100.                                                00000180
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000190
           MOVE '000000' TO VP-RESULT                                   00000200
           EXEC SQL                                                     00000210
             SELECT MINIMUM, MAXIMUM, RATE                              00000220
             INTO :WS-MIN, :WS-MAX, :VP-RATE                            00000230
             FROM SYNTH.BG_POLICY                                       00000240
             WHERE POLICY_ID = :VP-POLICY                               00000250
             AND SEGMENT = :VP-SEGMENT                                  00000260
           END-EXEC                                                     00000270
           EVALUATE SQLCODE                                             00000280
             WHEN ZERO                                                  00000290
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00000300
                   MOVE 'VP0004' TO VP-RESULT                           00000310
               END-IF                                                   00000320
             WHEN 100                                                   00000330
               MOVE 'VP0006' TO VP-RESULT                               00000340
             WHEN OTHER                                                 00000350
               MOVE 'VP0007' TO VP-RESULT                               00000360
           END-EVALUATE.                                                00000370
           GOBACK.                                                      00000380
