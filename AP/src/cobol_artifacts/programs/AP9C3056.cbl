       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AP9C3056.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE CUOTA                         00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY APNC3056.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'AP003056' TO VP-POLICY                             00000210
           END-IF                                                       00000220
           IF VP-AMOUNT < ZERO                                          00000230
               MOVE 'VP0001' TO VP-RESULT                               00000240
               GOBACK                                                   00000250
           END-IF                                                       00000260
           PERFORM 1000-DECISION                                        00000270
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000280
           GOBACK.                                                      00000290
       1000-DECISION.                                                   00000300
           EVALUATE VP-SEGMENT                                          00000310
             WHEN 001                                                   00000320
               MOVE 728 TO WS-MIN                                       00000330
               MOVE 53680 TO WS-MAX                                     00000340
               MOVE 0.1392 TO WS-RATE                                   00000350
               IF VP-STATE NOT = 'A'                                    00000360
                   MOVE 'VP0002' TO VP-RESULT                           00000370
               ELSE IF VP-CHANNEL NOT = 'S'                             00000380
                   MOVE 'VP0003' TO VP-RESULT                           00000390
               ELSE IF VP-AMOUNT < WS-MIN                               00000400
                    OR VP-AMOUNT > WS-MAX                               00000410
                   MOVE 'VP0004' TO VP-RESULT                           00000420
               ELSE                                                     00000430
                   MOVE WS-RATE TO VP-RATE                              00000440
               END-IF END-IF END-IF                                     00000450
             WHEN OTHER                                                 00000460
               MOVE 'VP0006' TO VP-RESULT                               00000470
           END-EVALUATE.                                                00000480
