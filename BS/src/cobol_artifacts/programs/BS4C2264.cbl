       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BS4C2264.                                            00000020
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
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE BSGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE BSTCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'BS002264' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'BS9C2264' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           PERFORM 2000-PARAMETRO                                       00000340
           GOBACK.                                                      00000350
       1000-DECISION.                                                   00000360
           EVALUATE VP-SEGMENT                                          00000370
             WHEN 001                                                   00000380
               MOVE 432 TO WS-MIN                                       00000390
               MOVE 39920 TO WS-MAX                                     00000400
               MOVE 0.0848 TO WS-RATE                                   00000410
               IF VP-STATE NOT = 'A'                                    00000420
                   MOVE 'VP0002' TO VP-RESULT                           00000430
               ELSE IF VP-CHANNEL NOT = 'S'                             00000440
                   MOVE 'VP0003' TO VP-RESULT                           00000450
               ELSE IF VP-AMOUNT < WS-MIN                               00000460
                    OR VP-AMOUNT > WS-MAX                               00000470
                   MOVE 'VP0004' TO VP-RESULT                           00000480
               ELSE                                                     00000490
                   MOVE WS-RATE TO VP-RATE                              00000500
               END-IF END-IF END-IF                                     00000510
             WHEN 002                                                   00000520
               MOVE 439 TO WS-MIN                                       00000530
               MOVE 39964 TO WS-MAX                                     00000540
               MOVE 0.0859 TO WS-RATE                                   00000550
               IF VP-STATE NOT = 'A'                                    00000560
                   MOVE 'VP0002' TO VP-RESULT                           00000570
               ELSE IF VP-CHANNEL NOT = 'T'                             00000580
                   MOVE 'VP0003' TO VP-RESULT                           00000590
               ELSE IF VP-AMOUNT < WS-MIN                               00000600
                    OR VP-AMOUNT > WS-MAX                               00000610
                   MOVE 'VP0004' TO VP-RESULT                           00000620
               ELSE                                                     00000630
                   MOVE WS-RATE TO VP-RATE                              00000640
               END-IF END-IF END-IF                                     00000650
             WHEN 003                                                   00000660
               MOVE 446 TO WS-MIN                                       00000670
               MOVE 40008 TO WS-MAX                                     00000680
               MOVE 0.0870 TO WS-RATE                                   00000690
               IF VP-STATE NOT = 'A'                                    00000700
                   MOVE 'VP0002' TO VP-RESULT                           00000710
               ELSE IF VP-CHANNEL NOT = 'D'                             00000720
                   MOVE 'VP0003' TO VP-RESULT                           00000730
               ELSE IF VP-AMOUNT < WS-MIN                               00000740
                    OR VP-AMOUNT > WS-MAX                               00000750
                   MOVE 'VP0004' TO VP-RESULT                           00000760
               ELSE                                                     00000770
                   MOVE WS-RATE TO VP-RATE                              00000780
               END-IF END-IF END-IF                                     00000790
             WHEN 004                                                   00000800
               MOVE 453 TO WS-MIN                                       00000810
               MOVE 40052 TO WS-MAX                                     00000820
               MOVE 0.0881 TO WS-RATE                                   00000830
               IF VP-STATE NOT = 'A'                                    00000840
                   MOVE 'VP0002' TO VP-RESULT                           00000850
               ELSE IF VP-CHANNEL NOT = 'S'                             00000860
                   MOVE 'VP0003' TO VP-RESULT                           00000870
               ELSE IF VP-AMOUNT < WS-MIN                               00000880
                    OR VP-AMOUNT > WS-MAX                               00000890
                   MOVE 'VP0004' TO VP-RESULT                           00000900
               ELSE                                                     00000910
                   MOVE WS-RATE TO VP-RATE                              00000920
               END-IF END-IF END-IF                                     00000930
             WHEN 005                                                   00000940
               MOVE 460 TO WS-MIN                                       00000950
               MOVE 40096 TO WS-MAX                                     00000960
               MOVE 0.0892 TO WS-RATE                                   00000970
               IF VP-STATE NOT = 'A'                                    00000980
                   MOVE 'VP0002' TO VP-RESULT                           00000990
               ELSE IF VP-CHANNEL NOT = 'T'                             00001000
                   MOVE 'VP0003' TO VP-RESULT                           00001010
               ELSE IF VP-AMOUNT < WS-MIN                               00001020
                    OR VP-AMOUNT > WS-MAX                               00001030
                   MOVE 'VP0004' TO VP-RESULT                           00001040
               ELSE                                                     00001050
                   MOVE WS-RATE TO VP-RATE                              00001060
               END-IF END-IF END-IF                                     00001070
             WHEN 006                                                   00001080
               MOVE 467 TO WS-MIN                                       00001090
               MOVE 40140 TO WS-MAX                                     00001100
               MOVE 0.0903 TO WS-RATE                                   00001110
               IF VP-STATE NOT = 'A'                                    00001120
                   MOVE 'VP0002' TO VP-RESULT                           00001130
               ELSE IF VP-CHANNEL NOT = 'D'                             00001140
                   MOVE 'VP0003' TO VP-RESULT                           00001150
               ELSE IF VP-AMOUNT < WS-MIN                               00001160
                    OR VP-AMOUNT > WS-MAX                               00001170
                   MOVE 'VP0004' TO VP-RESULT                           00001180
               ELSE                                                     00001190
                   MOVE WS-RATE TO VP-RATE                              00001200
               END-IF END-IF END-IF                                     00001210
             WHEN 007                                                   00001220
               MOVE 474 TO WS-MIN                                       00001230
               MOVE 40184 TO WS-MAX                                     00001240
               MOVE 0.0914 TO WS-RATE                                   00001250
               IF VP-STATE NOT = 'A'                                    00001260
                   MOVE 'VP0002' TO VP-RESULT                           00001270
               ELSE IF VP-CHANNEL NOT = 'S'                             00001280
                   MOVE 'VP0003' TO VP-RESULT                           00001290
               ELSE IF VP-AMOUNT < WS-MIN                               00001300
                    OR VP-AMOUNT > WS-MAX                               00001310
                   MOVE 'VP0004' TO VP-RESULT                           00001320
               ELSE                                                     00001330
                   MOVE WS-RATE TO VP-RATE                              00001340
               END-IF END-IF END-IF                                     00001350
             WHEN 008                                                   00001360
               MOVE 481 TO WS-MIN                                       00001370
               MOVE 40228 TO WS-MAX                                     00001380
               MOVE 0.0925 TO WS-RATE                                   00001390
               IF VP-STATE NOT = 'A'                                    00001400
                   MOVE 'VP0002' TO VP-RESULT                           00001410
               ELSE IF VP-CHANNEL NOT = 'T'                             00001420
                   MOVE 'VP0003' TO VP-RESULT                           00001430
               ELSE IF VP-AMOUNT < WS-MIN                               00001440
                    OR VP-AMOUNT > WS-MAX                               00001450
                   MOVE 'VP0004' TO VP-RESULT                           00001460
               ELSE                                                     00001470
                   MOVE WS-RATE TO VP-RATE                              00001480
               END-IF END-IF END-IF                                     00001490
             WHEN 009                                                   00001500
               MOVE 488 TO WS-MIN                                       00001510
               MOVE 40272 TO WS-MAX                                     00001520
               MOVE 0.0936 TO WS-RATE                                   00001530
               IF VP-STATE NOT = 'A'                                    00001540
                   MOVE 'VP0002' TO VP-RESULT                           00001550
               ELSE IF VP-CHANNEL NOT = 'D'                             00001560
                   MOVE 'VP0003' TO VP-RESULT                           00001570
               ELSE IF VP-AMOUNT < WS-MIN                               00001580
                    OR VP-AMOUNT > WS-MAX                               00001590
                   MOVE 'VP0004' TO VP-RESULT                           00001600
               ELSE                                                     00001610
                   MOVE WS-RATE TO VP-RATE                              00001620
               END-IF END-IF END-IF                                     00001630
             WHEN 010                                                   00001640
               MOVE 495 TO WS-MIN                                       00001650
               MOVE 40316 TO WS-MAX                                     00001660
               MOVE 0.0947 TO WS-RATE                                   00001670
               IF VP-STATE NOT = 'A'                                    00001680
                   MOVE 'VP0002' TO VP-RESULT                           00001690
               ELSE IF VP-CHANNEL NOT = 'S'                             00001700
                   MOVE 'VP0003' TO VP-RESULT                           00001710
               ELSE IF VP-AMOUNT < WS-MIN                               00001720
                    OR VP-AMOUNT > WS-MAX                               00001730
                   MOVE 'VP0004' TO VP-RESULT                           00001740
               ELSE                                                     00001750
                   MOVE WS-RATE TO VP-RATE                              00001760
               END-IF END-IF END-IF                                     00001770
             WHEN 011                                                   00001780
               MOVE 502 TO WS-MIN                                       00001790
               MOVE 40360 TO WS-MAX                                     00001800
               MOVE 0.0958 TO WS-RATE                                   00001810
               IF VP-STATE NOT = 'A'                                    00001820
                   MOVE 'VP0002' TO VP-RESULT                           00001830
               ELSE IF VP-CHANNEL NOT = 'T'                             00001840
                   MOVE 'VP0003' TO VP-RESULT                           00001850
               ELSE IF VP-AMOUNT < WS-MIN                               00001860
                    OR VP-AMOUNT > WS-MAX                               00001870
                   MOVE 'VP0004' TO VP-RESULT                           00001880
               ELSE                                                     00001890
                   MOVE WS-RATE TO VP-RATE                              00001900
               END-IF END-IF END-IF                                     00001910
             WHEN 012                                                   00001920
               MOVE 509 TO WS-MIN                                       00001930
               MOVE 40404 TO WS-MAX                                     00001940
               MOVE 0.0969 TO WS-RATE                                   00001950
               IF VP-STATE NOT = 'A'                                    00001960
                   MOVE 'VP0002' TO VP-RESULT                           00001970
               ELSE IF VP-CHANNEL NOT = 'D'                             00001980
                   MOVE 'VP0003' TO VP-RESULT                           00001990
               ELSE IF VP-AMOUNT < WS-MIN                               00002000
                    OR VP-AMOUNT > WS-MAX                               00002010
                   MOVE 'VP0004' TO VP-RESULT                           00002020
               ELSE                                                     00002030
                   MOVE WS-RATE TO VP-RATE                              00002040
               END-IF END-IF END-IF                                     00002050
             WHEN 013                                                   00002060
               MOVE 516 TO WS-MIN                                       00002070
               MOVE 40448 TO WS-MAX                                     00002080
               MOVE 0.0980 TO WS-RATE                                   00002090
               IF VP-STATE NOT = 'A'                                    00002100
                   MOVE 'VP0002' TO VP-RESULT                           00002110
               ELSE IF VP-CHANNEL NOT = 'S'                             00002120
                   MOVE 'VP0003' TO VP-RESULT                           00002130
               ELSE IF VP-AMOUNT < WS-MIN                               00002140
                    OR VP-AMOUNT > WS-MAX                               00002150
                   MOVE 'VP0004' TO VP-RESULT                           00002160
               ELSE                                                     00002170
                   MOVE WS-RATE TO VP-RATE                              00002180
               END-IF END-IF END-IF                                     00002190
             WHEN 014                                                   00002200
               MOVE 523 TO WS-MIN                                       00002210
               MOVE 40492 TO WS-MAX                                     00002220
               MOVE 0.0991 TO WS-RATE                                   00002230
               IF VP-STATE NOT = 'A'                                    00002240
                   MOVE 'VP0002' TO VP-RESULT                           00002250
               ELSE IF VP-CHANNEL NOT = 'T'                             00002260
                   MOVE 'VP0003' TO VP-RESULT                           00002270
               ELSE IF VP-AMOUNT < WS-MIN                               00002280
                    OR VP-AMOUNT > WS-MAX                               00002290
                   MOVE 'VP0004' TO VP-RESULT                           00002300
               ELSE                                                     00002310
                   MOVE WS-RATE TO VP-RATE                              00002320
               END-IF END-IF END-IF                                     00002330
             WHEN 015                                                   00002340
               MOVE 530 TO WS-MIN                                       00002350
               MOVE 40536 TO WS-MAX                                     00002360
               MOVE 0.1002 TO WS-RATE                                   00002370
               IF VP-STATE NOT = 'A'                                    00002380
                   MOVE 'VP0002' TO VP-RESULT                           00002390
               ELSE IF VP-CHANNEL NOT = 'D'                             00002400
                   MOVE 'VP0003' TO VP-RESULT                           00002410
               ELSE IF VP-AMOUNT < WS-MIN                               00002420
                    OR VP-AMOUNT > WS-MAX                               00002430
                   MOVE 'VP0004' TO VP-RESULT                           00002440
               ELSE                                                     00002450
                   MOVE WS-RATE TO VP-RATE                              00002460
               END-IF END-IF END-IF                                     00002470
             WHEN 016                                                   00002480
               MOVE 537 TO WS-MIN                                       00002490
               MOVE 40580 TO WS-MAX                                     00002500
               MOVE 0.1013 TO WS-RATE                                   00002510
               IF VP-STATE NOT = 'A'                                    00002520
                   MOVE 'VP0002' TO VP-RESULT                           00002530
               ELSE IF VP-CHANNEL NOT = 'S'                             00002540
                   MOVE 'VP0003' TO VP-RESULT                           00002550
               ELSE IF VP-AMOUNT < WS-MIN                               00002560
                    OR VP-AMOUNT > WS-MAX                               00002570
                   MOVE 'VP0004' TO VP-RESULT                           00002580
               ELSE                                                     00002590
                   MOVE WS-RATE TO VP-RATE                              00002600
               END-IF END-IF END-IF                                     00002610
             WHEN 017                                                   00002620
               MOVE 544 TO WS-MIN                                       00002630
               MOVE 40624 TO WS-MAX                                     00002640
               MOVE 0.1024 TO WS-RATE                                   00002650
               IF VP-STATE NOT = 'A'                                    00002660
                   MOVE 'VP0002' TO VP-RESULT                           00002670
               ELSE IF VP-CHANNEL NOT = 'T'                             00002680
                   MOVE 'VP0003' TO VP-RESULT                           00002690
               ELSE IF VP-AMOUNT < WS-MIN                               00002700
                    OR VP-AMOUNT > WS-MAX                               00002710
                   MOVE 'VP0004' TO VP-RESULT                           00002720
               ELSE                                                     00002730
                   MOVE WS-RATE TO VP-RATE                              00002740
               END-IF END-IF END-IF                                     00002750
             WHEN OTHER                                                 00002760
               MOVE 'VP0006' TO VP-RESULT                               00002770
           END-EVALUATE.                                                00002780
       2000-PARAMETRO.                                                  00002790
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00002800
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00002810
             FROM SYNTH.BS_POLICY                                       00002820
             WHERE POLICY_ID = :VP-POLICY                               00002830
               AND SEGMENT = :VP-SEGMENT                                00002840
           END-EXEC                                                     00002850
           EVALUATE SQLCODE                                             00002860
             WHEN ZERO                                                  00002870
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00002880
                   MOVE 'VP0004' TO VP-RESULT                           00002890
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00002900
             WHEN 100                                                   00002910
               MOVE 'VP0006' TO VP-RESULT                               00002920
             WHEN OTHER                                                 00002930
               MOVE 'VP0007' TO VP-RESULT                               00002940
           END-EVALUATE.                                                00002950
