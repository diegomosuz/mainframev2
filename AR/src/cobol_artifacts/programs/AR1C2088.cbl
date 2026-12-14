       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AR1C2088.                                            00000020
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
           MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH                      00000290
           EXEC CICS LINK                                               00000300
             PROGRAM('AR2C2088')                                        00000310
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LENGTH)                    00000320
             RESP(WS-RESP) END-EXEC                                     00000330
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000340
               MOVE 'VP0005' TO VP-RESULT                               00000350
           END-IF                                                       00000360
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000370
           GOBACK.                                                      00000380
       1000-DECISION.                                                   00000390
           EVALUATE VP-SEGMENT                                          00000400
             WHEN 001                                                   00000410
               MOVE 144 TO WS-MIN                                       00000420
               MOVE 36640 TO WS-MAX                                     00000430
               MOVE 0.4616 TO WS-RATE                                   00000440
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
             WHEN 002                                                   00000550
               MOVE 151 TO WS-MIN                                       00000560
               MOVE 36684 TO WS-MAX                                     00000570
               MOVE 0.4627 TO WS-RATE                                   00000580
               IF VP-STATE NOT = 'A'                                    00000590
                   MOVE 'VP0002' TO VP-RESULT                           00000600
               ELSE IF VP-CHANNEL NOT = 'D'                             00000610
                   MOVE 'VP0003' TO VP-RESULT                           00000620
               ELSE IF VP-AMOUNT < WS-MIN                               00000630
                    OR VP-AMOUNT > WS-MAX                               00000640
                   MOVE 'VP0004' TO VP-RESULT                           00000650
               ELSE                                                     00000660
                   MOVE WS-RATE TO VP-RATE                              00000670
               END-IF END-IF END-IF                                     00000680
             WHEN 003                                                   00000690
               MOVE 158 TO WS-MIN                                       00000700
               MOVE 36728 TO WS-MAX                                     00000710
               MOVE 0.4638 TO WS-RATE                                   00000720
               IF VP-STATE NOT = 'A'                                    00000730
                   MOVE 'VP0002' TO VP-RESULT                           00000740
               ELSE IF VP-CHANNEL NOT = 'S'                             00000750
                   MOVE 'VP0003' TO VP-RESULT                           00000760
               ELSE IF VP-AMOUNT < WS-MIN                               00000770
                    OR VP-AMOUNT > WS-MAX                               00000780
                   MOVE 'VP0004' TO VP-RESULT                           00000790
               ELSE                                                     00000800
                   MOVE WS-RATE TO VP-RATE                              00000810
               END-IF END-IF END-IF                                     00000820
             WHEN 004                                                   00000830
               MOVE 165 TO WS-MIN                                       00000840
               MOVE 36772 TO WS-MAX                                     00000850
               MOVE 0.4649 TO WS-RATE                                   00000860
               IF VP-STATE NOT = 'A'                                    00000870
                   MOVE 'VP0002' TO VP-RESULT                           00000880
               ELSE IF VP-CHANNEL NOT = 'T'                             00000890
                   MOVE 'VP0003' TO VP-RESULT                           00000900
               ELSE IF VP-AMOUNT < WS-MIN                               00000910
                    OR VP-AMOUNT > WS-MAX                               00000920
                   MOVE 'VP0004' TO VP-RESULT                           00000930
               ELSE                                                     00000940
                   MOVE WS-RATE TO VP-RATE                              00000950
               END-IF END-IF END-IF                                     00000960
             WHEN OTHER                                                 00000970
               MOVE 'VP0006' TO VP-RESULT                               00000980
           END-EVALUATE.                                                00000990
