       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG4C2220.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE CIERRE                        00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY BGNC2220.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE BGGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE BGTCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'BG002220' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'BG9C2220' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           MOVE 'TC4C0900' TO WS-PGM                                    00000340
           CALL WS-PGM USING DFHCOMMAREA                                00000350
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000360
           PERFORM 2000-PARAMETRO                                       00000370
           GOBACK.                                                      00000380
       1000-DECISION.                                                   00000390
           EVALUATE VP-SEGMENT                                          00000400
             WHEN 001                                                   00000410
               MOVE 860 TO WS-MIN                                       00000420
               MOVE 39600 TO WS-MAX                                     00000430
               MOVE 0.0540 TO WS-RATE                                   00000440
               IF VP-STATE NOT = 'A'                                    00000450
                   MOVE 'VP0002' TO VP-RESULT                           00000460
               ELSE IF VP-CHANNEL NOT = 'T'                             00000470
                   MOVE 'VP0003' TO VP-RESULT                           00000480
               ELSE IF VP-AMOUNT < WS-MIN                               00000490
                    OR VP-AMOUNT > WS-MAX                               00000500
                   MOVE 'VP0004' TO VP-RESULT                           00000510
               ELSE                                                     00000520
                   MOVE WS-RATE TO VP-RATE                              00000530
               END-IF END-IF END-IF                                     00000540
             WHEN OTHER                                                 00000550
               MOVE 'VP0006' TO VP-RESULT                               00000560
           END-EVALUATE.                                                00000570
       2000-PARAMETRO.                                                  00000580
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00000590
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00000600
             FROM SYNTH.BG_POLICY                                       00000610
             WHERE POLICY_ID = :VP-POLICY                               00000620
               AND SEGMENT = :VP-SEGMENT                                00000630
           END-EXEC                                                     00000640
           EVALUATE SQLCODE                                             00000650
             WHEN ZERO                                                  00000660
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00000670
                   MOVE 'VP0004' TO VP-RESULT                           00000680
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00000690
             WHEN 100                                                   00000700
               MOVE 'VP0006' TO VP-RESULT                               00000710
             WHEN OTHER                                                 00000720
               MOVE 'VP0007' TO VP-RESULT                               00000730
           END-EVALUATE.                                                00000740
