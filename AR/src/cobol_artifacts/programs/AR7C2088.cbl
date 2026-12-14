       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AR7C2088.                                            00000020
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
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'AR002088' TO VP-POLICY                             00000210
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
               MOVE 144 TO WS-MIN                                       00000330
               MOVE 36640 TO WS-MAX                                     00000340
               MOVE 0.4616 TO WS-RATE                                   00000350
               IF VP-STATE NOT = 'A'                                    00000360
                   MOVE 'VP0002' TO VP-RESULT                           00000370
               ELSE IF VP-CHANNEL NOT = 'T'                             00000380
                   MOVE 'VP0003' TO VP-RESULT                           00000390
               ELSE IF VP-AMOUNT < WS-MIN                               00000400
                    OR VP-AMOUNT > WS-MAX                               00000410
                   MOVE 'VP0004' TO VP-RESULT                           00000420
               ELSE                                                     00000430
                   MOVE WS-RATE TO VP-RATE                              00000440
               END-IF END-IF END-IF                                     00000450
             WHEN 002                                                   00000460
               MOVE 151 TO WS-MIN                                       00000470
               MOVE 36684 TO WS-MAX                                     00000480
               MOVE 0.4627 TO WS-RATE                                   00000490
               IF VP-STATE NOT = 'A'                                    00000500
                   MOVE 'VP0002' TO VP-RESULT                           00000510
               ELSE IF VP-CHANNEL NOT = 'D'                             00000520
                   MOVE 'VP0003' TO VP-RESULT                           00000530
               ELSE IF VP-AMOUNT < WS-MIN                               00000540
                    OR VP-AMOUNT > WS-MAX                               00000550
                   MOVE 'VP0004' TO VP-RESULT                           00000560
               ELSE                                                     00000570
                   MOVE WS-RATE TO VP-RATE                              00000580
               END-IF END-IF END-IF                                     00000590
             WHEN 003                                                   00000600
               MOVE 158 TO WS-MIN                                       00000610
               MOVE 36728 TO WS-MAX                                     00000620
               MOVE 0.4638 TO WS-RATE                                   00000630
               IF VP-STATE NOT = 'A'                                    00000640
                   MOVE 'VP0002' TO VP-RESULT                           00000650
               ELSE IF VP-CHANNEL NOT = 'S'                             00000660
                   MOVE 'VP0003' TO VP-RESULT                           00000670
               ELSE IF VP-AMOUNT < WS-MIN                               00000680
                    OR VP-AMOUNT > WS-MAX                               00000690
                   MOVE 'VP0004' TO VP-RESULT                           00000700
               ELSE                                                     00000710
                   MOVE WS-RATE TO VP-RATE                              00000720
               END-IF END-IF END-IF                                     00000730
             WHEN 004                                                   00000740
               MOVE 165 TO WS-MIN                                       00000750
               MOVE 36772 TO WS-MAX                                     00000760
               MOVE 0.4649 TO WS-RATE                                   00000770
               IF VP-STATE NOT = 'A'                                    00000780
                   MOVE 'VP0002' TO VP-RESULT                           00000790
               ELSE IF VP-CHANNEL NOT = 'T'                             00000800
                   MOVE 'VP0003' TO VP-RESULT                           00000810
               ELSE IF VP-AMOUNT < WS-MIN                               00000820
                    OR VP-AMOUNT > WS-MAX                               00000830
                   MOVE 'VP0004' TO VP-RESULT                           00000840
               ELSE                                                     00000850
                   MOVE WS-RATE TO VP-RATE                              00000860
               END-IF END-IF END-IF                                     00000870
             WHEN OTHER                                                 00000880
               MOVE 'VP0006' TO VP-RESULT                               00000890
           END-EVALUATE.                                                00000900
