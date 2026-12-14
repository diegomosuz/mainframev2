       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AR4C2088.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE ERROR                         00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY ARNC2088.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE ARGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE ARTCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'AR002088' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'AR9C2088' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           CALL 'TC4C0900' USING DFHCOMMAREA                            00000340
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000350
           PERFORM 2000-PARAMETRO                                       00000360
           GOBACK.                                                      00000370
       1000-DECISION.                                                   00000380
           EVALUATE VP-SEGMENT                                          00000390
             WHEN 001                                                   00000400
               MOVE 144 TO WS-MIN                                       00000410
               MOVE 36640 TO WS-MAX                                     00000420
               MOVE 0.4616 TO WS-RATE                                   00000430
               IF VP-STATE NOT = 'A'                                    00000440
                   MOVE 'VP0002' TO VP-RESULT                           00000450
               ELSE IF VP-CHANNEL NOT = 'T'                             00000460
                   MOVE 'VP0003' TO VP-RESULT                           00000470
               ELSE IF VP-AMOUNT < WS-MIN                               00000480
                    OR VP-AMOUNT > WS-MAX                               00000490
                   MOVE 'VP0004' TO VP-RESULT                           00000500
               ELSE                                                     00000510
                   MOVE WS-RATE TO VP-RATE                              00000520
               END-IF END-IF END-IF                                     00000530
             WHEN 002                                                   00000540
               MOVE 151 TO WS-MIN                                       00000550
               MOVE 36684 TO WS-MAX                                     00000560
               MOVE 0.4627 TO WS-RATE                                   00000570
               IF VP-STATE NOT = 'A'                                    00000580
                   MOVE 'VP0002' TO VP-RESULT                           00000590
               ELSE IF VP-CHANNEL NOT = 'D'                             00000600
                   MOVE 'VP0003' TO VP-RESULT                           00000610
               ELSE IF VP-AMOUNT < WS-MIN                               00000620
                    OR VP-AMOUNT > WS-MAX                               00000630
                   MOVE 'VP0004' TO VP-RESULT                           00000640
               ELSE                                                     00000650
                   MOVE WS-RATE TO VP-RATE                              00000660
               END-IF END-IF END-IF                                     00000670
             WHEN 003                                                   00000680
               MOVE 158 TO WS-MIN                                       00000690
               MOVE 36728 TO WS-MAX                                     00000700
               MOVE 0.4638 TO WS-RATE                                   00000710
               IF VP-STATE NOT = 'A'                                    00000720
                   MOVE 'VP0002' TO VP-RESULT                           00000730
               ELSE IF VP-CHANNEL NOT = 'S'                             00000740
                   MOVE 'VP0003' TO VP-RESULT                           00000750
               ELSE IF VP-AMOUNT < WS-MIN                               00000760
                    OR VP-AMOUNT > WS-MAX                               00000770
                   MOVE 'VP0004' TO VP-RESULT                           00000780
               ELSE                                                     00000790
                   MOVE WS-RATE TO VP-RATE                              00000800
               END-IF END-IF END-IF                                     00000810
             WHEN 004                                                   00000820
               MOVE 165 TO WS-MIN                                       00000830
               MOVE 36772 TO WS-MAX                                     00000840
               MOVE 0.4649 TO WS-RATE                                   00000850
               IF VP-STATE NOT = 'A'                                    00000860
                   MOVE 'VP0002' TO VP-RESULT                           00000870
               ELSE IF VP-CHANNEL NOT = 'T'                             00000880
                   MOVE 'VP0003' TO VP-RESULT                           00000890
               ELSE IF VP-AMOUNT < WS-MIN                               00000900
                    OR VP-AMOUNT > WS-MAX                               00000910
                   MOVE 'VP0004' TO VP-RESULT                           00000920
               ELSE                                                     00000930
                   MOVE WS-RATE TO VP-RATE                              00000940
               END-IF END-IF END-IF                                     00000950
             WHEN OTHER                                                 00000960
               MOVE 'VP0006' TO VP-RESULT                               00000970
           END-EVALUATE.                                                00000980
       2000-PARAMETRO.                                                  00000990
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00001000
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00001010
             FROM SYNTH.AR_POLICY                                       00001020
             WHERE POLICY_ID = :VP-POLICY                               00001030
               AND SEGMENT = :VP-SEGMENT                                00001040
           END-EXEC                                                     00001050
           EVALUATE SQLCODE                                             00001060
             WHEN ZERO                                                  00001070
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00001080
                   MOVE 'VP0004' TO VP-RESULT                           00001090
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00001100
             WHEN 100                                                   00001110
               MOVE 'VP0006' TO VP-RESULT                               00001120
             WHEN OTHER                                                 00001130
               MOVE 'VP0007' TO VP-RESULT                               00001140
           END-EVALUATE.                                                00001150
