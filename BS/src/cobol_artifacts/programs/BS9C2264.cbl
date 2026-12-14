       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BS9C2264.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE EXPOSICION                    00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY BSNC2264.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'BS002264' TO VP-POLICY                             00000210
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
               MOVE 432 TO WS-MIN                                       00000330
               MOVE 39920 TO WS-MAX                                     00000340
               MOVE 0.0848 TO WS-RATE                                   00000350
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
             WHEN 002                                                   00000460
               MOVE 439 TO WS-MIN                                       00000470
               MOVE 39964 TO WS-MAX                                     00000480
               MOVE 0.0859 TO WS-RATE                                   00000490
               IF VP-STATE NOT = 'A'                                    00000500
                   MOVE 'VP0002' TO VP-RESULT                           00000510
               ELSE IF VP-CHANNEL NOT = 'T'                             00000520
                   MOVE 'VP0003' TO VP-RESULT                           00000530
               ELSE IF VP-AMOUNT < WS-MIN                               00000540
                    OR VP-AMOUNT > WS-MAX                               00000550
                   MOVE 'VP0004' TO VP-RESULT                           00000560
               ELSE                                                     00000570
                   MOVE WS-RATE TO VP-RATE                              00000580
               END-IF END-IF END-IF                                     00000590
             WHEN 003                                                   00000600
               MOVE 446 TO WS-MIN                                       00000610
               MOVE 40008 TO WS-MAX                                     00000620
               MOVE 0.0870 TO WS-RATE                                   00000630
               IF VP-STATE NOT = 'A'                                    00000640
                   MOVE 'VP0002' TO VP-RESULT                           00000650
               ELSE IF VP-CHANNEL NOT = 'D'                             00000660
                   MOVE 'VP0003' TO VP-RESULT                           00000670
               ELSE IF VP-AMOUNT < WS-MIN                               00000680
                    OR VP-AMOUNT > WS-MAX                               00000690
                   MOVE 'VP0004' TO VP-RESULT                           00000700
               ELSE                                                     00000710
                   MOVE WS-RATE TO VP-RATE                              00000720
               END-IF END-IF END-IF                                     00000730
             WHEN 004                                                   00000740
               MOVE 453 TO WS-MIN                                       00000750
               MOVE 40052 TO WS-MAX                                     00000760
               MOVE 0.0881 TO WS-RATE                                   00000770
               IF VP-STATE NOT = 'A'                                    00000780
                   MOVE 'VP0002' TO VP-RESULT                           00000790
               ELSE IF VP-CHANNEL NOT = 'S'                             00000800
                   MOVE 'VP0003' TO VP-RESULT                           00000810
               ELSE IF VP-AMOUNT < WS-MIN                               00000820
                    OR VP-AMOUNT > WS-MAX                               00000830
                   MOVE 'VP0004' TO VP-RESULT                           00000840
               ELSE                                                     00000850
                   MOVE WS-RATE TO VP-RATE                              00000860
               END-IF END-IF END-IF                                     00000870
             WHEN 005                                                   00000880
               MOVE 460 TO WS-MIN                                       00000890
               MOVE 40096 TO WS-MAX                                     00000900
               MOVE 0.0892 TO WS-RATE                                   00000910
               IF VP-STATE NOT = 'A'                                    00000920
                   MOVE 'VP0002' TO VP-RESULT                           00000930
               ELSE IF VP-CHANNEL NOT = 'T'                             00000940
                   MOVE 'VP0003' TO VP-RESULT                           00000950
               ELSE IF VP-AMOUNT < WS-MIN                               00000960
                    OR VP-AMOUNT > WS-MAX                               00000970
                   MOVE 'VP0004' TO VP-RESULT                           00000980
               ELSE                                                     00000990
                   MOVE WS-RATE TO VP-RATE                              00001000
               END-IF END-IF END-IF                                     00001010
             WHEN 006                                                   00001020
               MOVE 467 TO WS-MIN                                       00001030
               MOVE 40140 TO WS-MAX                                     00001040
               MOVE 0.0903 TO WS-RATE                                   00001050
               IF VP-STATE NOT = 'A'                                    00001060
                   MOVE 'VP0002' TO VP-RESULT                           00001070
               ELSE IF VP-CHANNEL NOT = 'D'                             00001080
                   MOVE 'VP0003' TO VP-RESULT                           00001090
               ELSE IF VP-AMOUNT < WS-MIN                               00001100
                    OR VP-AMOUNT > WS-MAX                               00001110
                   MOVE 'VP0004' TO VP-RESULT                           00001120
               ELSE                                                     00001130
                   MOVE WS-RATE TO VP-RATE                              00001140
               END-IF END-IF END-IF                                     00001150
             WHEN 007                                                   00001160
               MOVE 474 TO WS-MIN                                       00001170
               MOVE 40184 TO WS-MAX                                     00001180
               MOVE 0.0914 TO WS-RATE                                   00001190
               IF VP-STATE NOT = 'A'                                    00001200
                   MOVE 'VP0002' TO VP-RESULT                           00001210
               ELSE IF VP-CHANNEL NOT = 'S'                             00001220
                   MOVE 'VP0003' TO VP-RESULT                           00001230
               ELSE IF VP-AMOUNT < WS-MIN                               00001240
                    OR VP-AMOUNT > WS-MAX                               00001250
                   MOVE 'VP0004' TO VP-RESULT                           00001260
               ELSE                                                     00001270
                   MOVE WS-RATE TO VP-RATE                              00001280
               END-IF END-IF END-IF                                     00001290
             WHEN 008                                                   00001300
               MOVE 481 TO WS-MIN                                       00001310
               MOVE 40228 TO WS-MAX                                     00001320
               MOVE 0.0925 TO WS-RATE                                   00001330
               IF VP-STATE NOT = 'A'                                    00001340
                   MOVE 'VP0002' TO VP-RESULT                           00001350
               ELSE IF VP-CHANNEL NOT = 'T'                             00001360
                   MOVE 'VP0003' TO VP-RESULT                           00001370
               ELSE IF VP-AMOUNT < WS-MIN                               00001380
                    OR VP-AMOUNT > WS-MAX                               00001390
                   MOVE 'VP0004' TO VP-RESULT                           00001400
               ELSE                                                     00001410
                   MOVE WS-RATE TO VP-RATE                              00001420
               END-IF END-IF END-IF                                     00001430
             WHEN 009                                                   00001440
               MOVE 488 TO WS-MIN                                       00001450
               MOVE 40272 TO WS-MAX                                     00001460
               MOVE 0.0936 TO WS-RATE                                   00001470
               IF VP-STATE NOT = 'A'                                    00001480
                   MOVE 'VP0002' TO VP-RESULT                           00001490
               ELSE IF VP-CHANNEL NOT = 'D'                             00001500
                   MOVE 'VP0003' TO VP-RESULT                           00001510
               ELSE IF VP-AMOUNT < WS-MIN                               00001520
                    OR VP-AMOUNT > WS-MAX                               00001530
                   MOVE 'VP0004' TO VP-RESULT                           00001540
               ELSE                                                     00001550
                   MOVE WS-RATE TO VP-RATE                              00001560
               END-IF END-IF END-IF                                     00001570
             WHEN 010                                                   00001580
               MOVE 495 TO WS-MIN                                       00001590
               MOVE 40316 TO WS-MAX                                     00001600
               MOVE 0.0947 TO WS-RATE                                   00001610
               IF VP-STATE NOT = 'A'                                    00001620
                   MOVE 'VP0002' TO VP-RESULT                           00001630
               ELSE IF VP-CHANNEL NOT = 'S'                             00001640
                   MOVE 'VP0003' TO VP-RESULT                           00001650
               ELSE IF VP-AMOUNT < WS-MIN                               00001660
                    OR VP-AMOUNT > WS-MAX                               00001670
                   MOVE 'VP0004' TO VP-RESULT                           00001680
               ELSE                                                     00001690
                   MOVE WS-RATE TO VP-RATE                              00001700
               END-IF END-IF END-IF                                     00001710
             WHEN 011                                                   00001720
               MOVE 502 TO WS-MIN                                       00001730
               MOVE 40360 TO WS-MAX                                     00001740
               MOVE 0.0958 TO WS-RATE                                   00001750
               IF VP-STATE NOT = 'A'                                    00001760
                   MOVE 'VP0002' TO VP-RESULT                           00001770
               ELSE IF VP-CHANNEL NOT = 'T'                             00001780
                   MOVE 'VP0003' TO VP-RESULT                           00001790
               ELSE IF VP-AMOUNT < WS-MIN                               00001800
                    OR VP-AMOUNT > WS-MAX                               00001810
                   MOVE 'VP0004' TO VP-RESULT                           00001820
               ELSE                                                     00001830
                   MOVE WS-RATE TO VP-RATE                              00001840
               END-IF END-IF END-IF                                     00001850
             WHEN 012                                                   00001860
               MOVE 509 TO WS-MIN                                       00001870
               MOVE 40404 TO WS-MAX                                     00001880
               MOVE 0.0969 TO WS-RATE                                   00001890
               IF VP-STATE NOT = 'A'                                    00001900
                   MOVE 'VP0002' TO VP-RESULT                           00001910
               ELSE IF VP-CHANNEL NOT = 'D'                             00001920
                   MOVE 'VP0003' TO VP-RESULT                           00001930
               ELSE IF VP-AMOUNT < WS-MIN                               00001940
                    OR VP-AMOUNT > WS-MAX                               00001950
                   MOVE 'VP0004' TO VP-RESULT                           00001960
               ELSE                                                     00001970
                   MOVE WS-RATE TO VP-RATE                              00001980
               END-IF END-IF END-IF                                     00001990
             WHEN 013                                                   00002000
               MOVE 516 TO WS-MIN                                       00002010
               MOVE 40448 TO WS-MAX                                     00002020
               MOVE 0.0980 TO WS-RATE                                   00002030
               IF VP-STATE NOT = 'A'                                    00002040
                   MOVE 'VP0002' TO VP-RESULT                           00002050
               ELSE IF VP-CHANNEL NOT = 'S'                             00002060
                   MOVE 'VP0003' TO VP-RESULT                           00002070
               ELSE IF VP-AMOUNT < WS-MIN                               00002080
                    OR VP-AMOUNT > WS-MAX                               00002090
                   MOVE 'VP0004' TO VP-RESULT                           00002100
               ELSE                                                     00002110
                   MOVE WS-RATE TO VP-RATE                              00002120
               END-IF END-IF END-IF                                     00002130
             WHEN 014                                                   00002140
               MOVE 523 TO WS-MIN                                       00002150
               MOVE 40492 TO WS-MAX                                     00002160
               MOVE 0.0991 TO WS-RATE                                   00002170
               IF VP-STATE NOT = 'A'                                    00002180
                   MOVE 'VP0002' TO VP-RESULT                           00002190
               ELSE IF VP-CHANNEL NOT = 'T'                             00002200
                   MOVE 'VP0003' TO VP-RESULT                           00002210
               ELSE IF VP-AMOUNT < WS-MIN                               00002220
                    OR VP-AMOUNT > WS-MAX                               00002230
                   MOVE 'VP0004' TO VP-RESULT                           00002240
               ELSE                                                     00002250
                   MOVE WS-RATE TO VP-RATE                              00002260
               END-IF END-IF END-IF                                     00002270
             WHEN 015                                                   00002280
               MOVE 530 TO WS-MIN                                       00002290
               MOVE 40536 TO WS-MAX                                     00002300
               MOVE 0.1002 TO WS-RATE                                   00002310
               IF VP-STATE NOT = 'A'                                    00002320
                   MOVE 'VP0002' TO VP-RESULT                           00002330
               ELSE IF VP-CHANNEL NOT = 'D'                             00002340
                   MOVE 'VP0003' TO VP-RESULT                           00002350
               ELSE IF VP-AMOUNT < WS-MIN                               00002360
                    OR VP-AMOUNT > WS-MAX                               00002370
                   MOVE 'VP0004' TO VP-RESULT                           00002380
               ELSE                                                     00002390
                   MOVE WS-RATE TO VP-RATE                              00002400
               END-IF END-IF END-IF                                     00002410
             WHEN 016                                                   00002420
               MOVE 537 TO WS-MIN                                       00002430
               MOVE 40580 TO WS-MAX                                     00002440
               MOVE 0.1013 TO WS-RATE                                   00002450
               IF VP-STATE NOT = 'A'                                    00002460
                   MOVE 'VP0002' TO VP-RESULT                           00002470
               ELSE IF VP-CHANNEL NOT = 'S'                             00002480
                   MOVE 'VP0003' TO VP-RESULT                           00002490
               ELSE IF VP-AMOUNT < WS-MIN                               00002500
                    OR VP-AMOUNT > WS-MAX                               00002510
                   MOVE 'VP0004' TO VP-RESULT                           00002520
               ELSE                                                     00002530
                   MOVE WS-RATE TO VP-RATE                              00002540
               END-IF END-IF END-IF                                     00002550
             WHEN 017                                                   00002560
               MOVE 544 TO WS-MIN                                       00002570
               MOVE 40624 TO WS-MAX                                     00002580
               MOVE 0.1024 TO WS-RATE                                   00002590
               IF VP-STATE NOT = 'A'                                    00002600
                   MOVE 'VP0002' TO VP-RESULT                           00002610
               ELSE IF VP-CHANNEL NOT = 'T'                             00002620
                   MOVE 'VP0003' TO VP-RESULT                           00002630
               ELSE IF VP-AMOUNT < WS-MIN                               00002640
                    OR VP-AMOUNT > WS-MAX                               00002650
                   MOVE 'VP0004' TO VP-RESULT                           00002660
               ELSE                                                     00002670
                   MOVE WS-RATE TO VP-RATE                              00002680
               END-IF END-IF END-IF                                     00002690
             WHEN OTHER                                                 00002700
               MOVE 'VP0006' TO VP-RESULT                               00002710
           END-EVALUATE.                                                00002720
