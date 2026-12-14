       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AC3C2044.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE FACULTAD                      00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 6.x                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY ACNC2044.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'AC002044' TO VP-POLICY                             00000210
           END-IF                                                       00000220
           IF VP-AMOUNT < ZERO                                          00000230
               MOVE 'VP0001' TO VP-RESULT                               00000240
               GOBACK                                                   00000250
           END-IF                                                       00000260
           PERFORM 1000-DECISION                                        00000270
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000280
           CALL 'AC4C2044' USING DFHCOMMAREA                            00000290
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000300
           GOBACK.                                                      00000310
       1000-DECISION.                                                   00000320
           EVALUATE VP-SEGMENT                                          00000330
             WHEN 001                                                   00000340
               MOVE 572 TO WS-MIN                                       00000350
               MOVE 36320 TO WS-MAX                                     00000360
               MOVE 0.4308 TO WS-RATE                                   00000370
               IF VP-STATE NOT = 'A'                                    00000380
                   MOVE 'VP0002' TO VP-RESULT                           00000390
               ELSE IF VP-CHANNEL NOT = 'D'                             00000400
                   MOVE 'VP0003' TO VP-RESULT                           00000410
               ELSE IF VP-AMOUNT < WS-MIN                               00000420
                    OR VP-AMOUNT > WS-MAX                               00000430
                   MOVE 'VP0004' TO VP-RESULT                           00000440
               ELSE                                                     00000450
                   MOVE WS-RATE TO VP-RATE                              00000460
               END-IF END-IF END-IF                                     00000470
             WHEN 002                                                   00000480
               MOVE 579 TO WS-MIN                                       00000490
               MOVE 36364 TO WS-MAX                                     00000500
               MOVE 0.4319 TO WS-RATE                                   00000510
               IF VP-STATE NOT = 'A'                                    00000520
                   MOVE 'VP0002' TO VP-RESULT                           00000530
               ELSE IF VP-CHANNEL NOT = 'S'                             00000540
                   MOVE 'VP0003' TO VP-RESULT                           00000550
               ELSE IF VP-AMOUNT < WS-MIN                               00000560
                    OR VP-AMOUNT > WS-MAX                               00000570
                   MOVE 'VP0004' TO VP-RESULT                           00000580
               ELSE                                                     00000590
                   MOVE WS-RATE TO VP-RATE                              00000600
               END-IF END-IF END-IF                                     00000610
             WHEN 003                                                   00000620
               MOVE 586 TO WS-MIN                                       00000630
               MOVE 36408 TO WS-MAX                                     00000640
               MOVE 0.4330 TO WS-RATE                                   00000650
               IF VP-STATE NOT = 'A'                                    00000660
                   MOVE 'VP0002' TO VP-RESULT                           00000670
               ELSE IF VP-CHANNEL NOT = 'T'                             00000680
                   MOVE 'VP0003' TO VP-RESULT                           00000690
               ELSE IF VP-AMOUNT < WS-MIN                               00000700
                    OR VP-AMOUNT > WS-MAX                               00000710
                   MOVE 'VP0004' TO VP-RESULT                           00000720
               ELSE                                                     00000730
                   MOVE WS-RATE TO VP-RATE                              00000740
               END-IF END-IF END-IF                                     00000750
             WHEN 004                                                   00000760
               MOVE 593 TO WS-MIN                                       00000770
               MOVE 36452 TO WS-MAX                                     00000780
               MOVE 0.4341 TO WS-RATE                                   00000790
               IF VP-STATE NOT = 'A'                                    00000800
                   MOVE 'VP0002' TO VP-RESULT                           00000810
               ELSE IF VP-CHANNEL NOT = 'D'                             00000820
                   MOVE 'VP0003' TO VP-RESULT                           00000830
               ELSE IF VP-AMOUNT < WS-MIN                               00000840
                    OR VP-AMOUNT > WS-MAX                               00000850
                   MOVE 'VP0004' TO VP-RESULT                           00000860
               ELSE                                                     00000870
                   MOVE WS-RATE TO VP-RATE                              00000880
               END-IF END-IF END-IF                                     00000890
             WHEN 005                                                   00000900
               MOVE 600 TO WS-MIN                                       00000910
               MOVE 36496 TO WS-MAX                                     00000920
               MOVE 0.4352 TO WS-RATE                                   00000930
               IF VP-STATE NOT = 'A'                                    00000940
                   MOVE 'VP0002' TO VP-RESULT                           00000950
               ELSE IF VP-CHANNEL NOT = 'S'                             00000960
                   MOVE 'VP0003' TO VP-RESULT                           00000970
               ELSE IF VP-AMOUNT < WS-MIN                               00000980
                    OR VP-AMOUNT > WS-MAX                               00000990
                   MOVE 'VP0004' TO VP-RESULT                           00001000
               ELSE                                                     00001010
                   MOVE WS-RATE TO VP-RATE                              00001020
               END-IF END-IF END-IF                                     00001030
             WHEN 006                                                   00001040
               MOVE 607 TO WS-MIN                                       00001050
               MOVE 36540 TO WS-MAX                                     00001060
               MOVE 0.4363 TO WS-RATE                                   00001070
               IF VP-STATE NOT = 'A'                                    00001080
                   MOVE 'VP0002' TO VP-RESULT                           00001090
               ELSE IF VP-CHANNEL NOT = 'T'                             00001100
                   MOVE 'VP0003' TO VP-RESULT                           00001110
               ELSE IF VP-AMOUNT < WS-MIN                               00001120
                    OR VP-AMOUNT > WS-MAX                               00001130
                   MOVE 'VP0004' TO VP-RESULT                           00001140
               ELSE                                                     00001150
                   MOVE WS-RATE TO VP-RATE                              00001160
               END-IF END-IF END-IF                                     00001170
             WHEN 007                                                   00001180
               MOVE 614 TO WS-MIN                                       00001190
               MOVE 36584 TO WS-MAX                                     00001200
               MOVE 0.4374 TO WS-RATE                                   00001210
               IF VP-STATE NOT = 'A'                                    00001220
                   MOVE 'VP0002' TO VP-RESULT                           00001230
               ELSE IF VP-CHANNEL NOT = 'D'                             00001240
                   MOVE 'VP0003' TO VP-RESULT                           00001250
               ELSE IF VP-AMOUNT < WS-MIN                               00001260
                    OR VP-AMOUNT > WS-MAX                               00001270
                   MOVE 'VP0004' TO VP-RESULT                           00001280
               ELSE                                                     00001290
                   MOVE WS-RATE TO VP-RATE                              00001300
               END-IF END-IF END-IF                                     00001310
             WHEN 008                                                   00001320
               MOVE 621 TO WS-MIN                                       00001330
               MOVE 36628 TO WS-MAX                                     00001340
               MOVE 0.4385 TO WS-RATE                                   00001350
               IF VP-STATE NOT = 'A'                                    00001360
                   MOVE 'VP0002' TO VP-RESULT                           00001370
               ELSE IF VP-CHANNEL NOT = 'S'                             00001380
                   MOVE 'VP0003' TO VP-RESULT                           00001390
               ELSE IF VP-AMOUNT < WS-MIN                               00001400
                    OR VP-AMOUNT > WS-MAX                               00001410
                   MOVE 'VP0004' TO VP-RESULT                           00001420
               ELSE                                                     00001430
                   MOVE WS-RATE TO VP-RATE                              00001440
               END-IF END-IF END-IF                                     00001450
             WHEN 009                                                   00001460
               MOVE 628 TO WS-MIN                                       00001470
               MOVE 36672 TO WS-MAX                                     00001480
               MOVE 0.4396 TO WS-RATE                                   00001490
               IF VP-STATE NOT = 'A'                                    00001500
                   MOVE 'VP0002' TO VP-RESULT                           00001510
               ELSE IF VP-CHANNEL NOT = 'T'                             00001520
                   MOVE 'VP0003' TO VP-RESULT                           00001530
               ELSE IF VP-AMOUNT < WS-MIN                               00001540
                    OR VP-AMOUNT > WS-MAX                               00001550
                   MOVE 'VP0004' TO VP-RESULT                           00001560
               ELSE                                                     00001570
                   MOVE WS-RATE TO VP-RATE                              00001580
               END-IF END-IF END-IF                                     00001590
             WHEN 010                                                   00001600
               MOVE 635 TO WS-MIN                                       00001610
               MOVE 36716 TO WS-MAX                                     00001620
               MOVE 0.4407 TO WS-RATE                                   00001630
               IF VP-STATE NOT = 'A'                                    00001640
                   MOVE 'VP0002' TO VP-RESULT                           00001650
               ELSE IF VP-CHANNEL NOT = 'D'                             00001660
                   MOVE 'VP0003' TO VP-RESULT                           00001670
               ELSE IF VP-AMOUNT < WS-MIN                               00001680
                    OR VP-AMOUNT > WS-MAX                               00001690
                   MOVE 'VP0004' TO VP-RESULT                           00001700
               ELSE                                                     00001710
                   MOVE WS-RATE TO VP-RATE                              00001720
               END-IF END-IF END-IF                                     00001730
             WHEN 011                                                   00001740
               MOVE 642 TO WS-MIN                                       00001750
               MOVE 36760 TO WS-MAX                                     00001760
               MOVE 0.4418 TO WS-RATE                                   00001770
               IF VP-STATE NOT = 'A'                                    00001780
                   MOVE 'VP0002' TO VP-RESULT                           00001790
               ELSE IF VP-CHANNEL NOT = 'S'                             00001800
                   MOVE 'VP0003' TO VP-RESULT                           00001810
               ELSE IF VP-AMOUNT < WS-MIN                               00001820
                    OR VP-AMOUNT > WS-MAX                               00001830
                   MOVE 'VP0004' TO VP-RESULT                           00001840
               ELSE                                                     00001850
                   MOVE WS-RATE TO VP-RATE                              00001860
               END-IF END-IF END-IF                                     00001870
             WHEN 012                                                   00001880
               MOVE 649 TO WS-MIN                                       00001890
               MOVE 36804 TO WS-MAX                                     00001900
               MOVE 0.4429 TO WS-RATE                                   00001910
               IF VP-STATE NOT = 'A'                                    00001920
                   MOVE 'VP0002' TO VP-RESULT                           00001930
               ELSE IF VP-CHANNEL NOT = 'T'                             00001940
                   MOVE 'VP0003' TO VP-RESULT                           00001950
               ELSE IF VP-AMOUNT < WS-MIN                               00001960
                    OR VP-AMOUNT > WS-MAX                               00001970
                   MOVE 'VP0004' TO VP-RESULT                           00001980
               ELSE                                                     00001990
                   MOVE WS-RATE TO VP-RATE                              00002000
               END-IF END-IF END-IF                                     00002010
             WHEN 013                                                   00002020
               MOVE 656 TO WS-MIN                                       00002030
               MOVE 36848 TO WS-MAX                                     00002040
               MOVE 0.4440 TO WS-RATE                                   00002050
               IF VP-STATE NOT = 'A'                                    00002060
                   MOVE 'VP0002' TO VP-RESULT                           00002070
               ELSE IF VP-CHANNEL NOT = 'D'                             00002080
                   MOVE 'VP0003' TO VP-RESULT                           00002090
               ELSE IF VP-AMOUNT < WS-MIN                               00002100
                    OR VP-AMOUNT > WS-MAX                               00002110
                   MOVE 'VP0004' TO VP-RESULT                           00002120
               ELSE                                                     00002130
                   MOVE WS-RATE TO VP-RATE                              00002140
               END-IF END-IF END-IF                                     00002150
             WHEN 014                                                   00002160
               MOVE 663 TO WS-MIN                                       00002170
               MOVE 36892 TO WS-MAX                                     00002180
               MOVE 0.4451 TO WS-RATE                                   00002190
               IF VP-STATE NOT = 'A'                                    00002200
                   MOVE 'VP0002' TO VP-RESULT                           00002210
               ELSE IF VP-CHANNEL NOT = 'S'                             00002220
                   MOVE 'VP0003' TO VP-RESULT                           00002230
               ELSE IF VP-AMOUNT < WS-MIN                               00002240
                    OR VP-AMOUNT > WS-MAX                               00002250
                   MOVE 'VP0004' TO VP-RESULT                           00002260
               ELSE                                                     00002270
                   MOVE WS-RATE TO VP-RATE                              00002280
               END-IF END-IF END-IF                                     00002290
             WHEN 015                                                   00002300
               MOVE 670 TO WS-MIN                                       00002310
               MOVE 36936 TO WS-MAX                                     00002320
               MOVE 0.4462 TO WS-RATE                                   00002330
               IF VP-STATE NOT = 'A'                                    00002340
                   MOVE 'VP0002' TO VP-RESULT                           00002350
               ELSE IF VP-CHANNEL NOT = 'T'                             00002360
                   MOVE 'VP0003' TO VP-RESULT                           00002370
               ELSE IF VP-AMOUNT < WS-MIN                               00002380
                    OR VP-AMOUNT > WS-MAX                               00002390
                   MOVE 'VP0004' TO VP-RESULT                           00002400
               ELSE                                                     00002410
                   MOVE WS-RATE TO VP-RATE                              00002420
               END-IF END-IF END-IF                                     00002430
             WHEN 016                                                   00002440
               MOVE 677 TO WS-MIN                                       00002450
               MOVE 36980 TO WS-MAX                                     00002460
               MOVE 0.4473 TO WS-RATE                                   00002470
               IF VP-STATE NOT = 'A'                                    00002480
                   MOVE 'VP0002' TO VP-RESULT                           00002490
               ELSE IF VP-CHANNEL NOT = 'D'                             00002500
                   MOVE 'VP0003' TO VP-RESULT                           00002510
               ELSE IF VP-AMOUNT < WS-MIN                               00002520
                    OR VP-AMOUNT > WS-MAX                               00002530
                   MOVE 'VP0004' TO VP-RESULT                           00002540
               ELSE                                                     00002550
                   MOVE WS-RATE TO VP-RATE                              00002560
               END-IF END-IF END-IF                                     00002570
             WHEN 017                                                   00002580
               MOVE 684 TO WS-MIN                                       00002590
               MOVE 37024 TO WS-MAX                                     00002600
               MOVE 0.4484 TO WS-RATE                                   00002610
               IF VP-STATE NOT = 'A'                                    00002620
                   MOVE 'VP0002' TO VP-RESULT                           00002630
               ELSE IF VP-CHANNEL NOT = 'S'                             00002640
                   MOVE 'VP0003' TO VP-RESULT                           00002650
               ELSE IF VP-AMOUNT < WS-MIN                               00002660
                    OR VP-AMOUNT > WS-MAX                               00002670
                   MOVE 'VP0004' TO VP-RESULT                           00002680
               ELSE                                                     00002690
                   MOVE WS-RATE TO VP-RATE                              00002700
               END-IF END-IF END-IF                                     00002710
             WHEN 018                                                   00002720
               MOVE 691 TO WS-MIN                                       00002730
               MOVE 37068 TO WS-MAX                                     00002740
               MOVE 0.4495 TO WS-RATE                                   00002750
               IF VP-STATE NOT = 'A'                                    00002760
                   MOVE 'VP0002' TO VP-RESULT                           00002770
               ELSE IF VP-CHANNEL NOT = 'T'                             00002780
                   MOVE 'VP0003' TO VP-RESULT                           00002790
               ELSE IF VP-AMOUNT < WS-MIN                               00002800
                    OR VP-AMOUNT > WS-MAX                               00002810
                   MOVE 'VP0004' TO VP-RESULT                           00002820
               ELSE                                                     00002830
                   MOVE WS-RATE TO VP-RATE                              00002840
               END-IF END-IF END-IF                                     00002850
             WHEN 019                                                   00002860
               MOVE 698 TO WS-MIN                                       00002870
               MOVE 37112 TO WS-MAX                                     00002880
               MOVE 0.4506 TO WS-RATE                                   00002890
               IF VP-STATE NOT = 'A'                                    00002900
                   MOVE 'VP0002' TO VP-RESULT                           00002910
               ELSE IF VP-CHANNEL NOT = 'D'                             00002920
                   MOVE 'VP0003' TO VP-RESULT                           00002930
               ELSE IF VP-AMOUNT < WS-MIN                               00002940
                    OR VP-AMOUNT > WS-MAX                               00002950
                   MOVE 'VP0004' TO VP-RESULT                           00002960
               ELSE                                                     00002970
                   MOVE WS-RATE TO VP-RATE                              00002980
               END-IF END-IF END-IF                                     00002990
             WHEN 020                                                   00003000
               MOVE 705 TO WS-MIN                                       00003010
               MOVE 37156 TO WS-MAX                                     00003020
               MOVE 0.4517 TO WS-RATE                                   00003030
               IF VP-STATE NOT = 'A'                                    00003040
                   MOVE 'VP0002' TO VP-RESULT                           00003050
               ELSE IF VP-CHANNEL NOT = 'S'                             00003060
                   MOVE 'VP0003' TO VP-RESULT                           00003070
               ELSE IF VP-AMOUNT < WS-MIN                               00003080
                    OR VP-AMOUNT > WS-MAX                               00003090
                   MOVE 'VP0004' TO VP-RESULT                           00003100
               ELSE                                                     00003110
                   MOVE WS-RATE TO VP-RATE                              00003120
               END-IF END-IF END-IF                                     00003130
             WHEN 021                                                   00003140
               MOVE 712 TO WS-MIN                                       00003150
               MOVE 37200 TO WS-MAX                                     00003160
               MOVE 0.4528 TO WS-RATE                                   00003170
               IF VP-STATE NOT = 'A'                                    00003180
                   MOVE 'VP0002' TO VP-RESULT                           00003190
               ELSE IF VP-CHANNEL NOT = 'T'                             00003200
                   MOVE 'VP0003' TO VP-RESULT                           00003210
               ELSE IF VP-AMOUNT < WS-MIN                               00003220
                    OR VP-AMOUNT > WS-MAX                               00003230
                   MOVE 'VP0004' TO VP-RESULT                           00003240
               ELSE                                                     00003250
                   MOVE WS-RATE TO VP-RATE                              00003260
               END-IF END-IF END-IF                                     00003270
             WHEN 022                                                   00003280
               MOVE 719 TO WS-MIN                                       00003290
               MOVE 37244 TO WS-MAX                                     00003300
               MOVE 0.4539 TO WS-RATE                                   00003310
               IF VP-STATE NOT = 'A'                                    00003320
                   MOVE 'VP0002' TO VP-RESULT                           00003330
               ELSE IF VP-CHANNEL NOT = 'D'                             00003340
                   MOVE 'VP0003' TO VP-RESULT                           00003350
               ELSE IF VP-AMOUNT < WS-MIN                               00003360
                    OR VP-AMOUNT > WS-MAX                               00003370
                   MOVE 'VP0004' TO VP-RESULT                           00003380
               ELSE                                                     00003390
                   MOVE WS-RATE TO VP-RATE                              00003400
               END-IF END-IF END-IF                                     00003410
             WHEN 023                                                   00003420
               MOVE 726 TO WS-MIN                                       00003430
               MOVE 37288 TO WS-MAX                                     00003440
               MOVE 0.4550 TO WS-RATE                                   00003450
               IF VP-STATE NOT = 'A'                                    00003460
                   MOVE 'VP0002' TO VP-RESULT                           00003470
               ELSE IF VP-CHANNEL NOT = 'S'                             00003480
                   MOVE 'VP0003' TO VP-RESULT                           00003490
               ELSE IF VP-AMOUNT < WS-MIN                               00003500
                    OR VP-AMOUNT > WS-MAX                               00003510
                   MOVE 'VP0004' TO VP-RESULT                           00003520
               ELSE                                                     00003530
                   MOVE WS-RATE TO VP-RATE                              00003540
               END-IF END-IF END-IF                                     00003550
             WHEN 024                                                   00003560
               MOVE 733 TO WS-MIN                                       00003570
               MOVE 37332 TO WS-MAX                                     00003580
               MOVE 0.4561 TO WS-RATE                                   00003590
               IF VP-STATE NOT = 'A'                                    00003600
                   MOVE 'VP0002' TO VP-RESULT                           00003610
               ELSE IF VP-CHANNEL NOT = 'T'                             00003620
                   MOVE 'VP0003' TO VP-RESULT                           00003630
               ELSE IF VP-AMOUNT < WS-MIN                               00003640
                    OR VP-AMOUNT > WS-MAX                               00003650
                   MOVE 'VP0004' TO VP-RESULT                           00003660
               ELSE                                                     00003670
                   MOVE WS-RATE TO VP-RATE                              00003680
               END-IF END-IF END-IF                                     00003690
             WHEN 025                                                   00003700
               MOVE 740 TO WS-MIN                                       00003710
               MOVE 37376 TO WS-MAX                                     00003720
               MOVE 0.4572 TO WS-RATE                                   00003730
               IF VP-STATE NOT = 'A'                                    00003740
                   MOVE 'VP0002' TO VP-RESULT                           00003750
               ELSE IF VP-CHANNEL NOT = 'D'                             00003760
                   MOVE 'VP0003' TO VP-RESULT                           00003770
               ELSE IF VP-AMOUNT < WS-MIN                               00003780
                    OR VP-AMOUNT > WS-MAX                               00003790
                   MOVE 'VP0004' TO VP-RESULT                           00003800
               ELSE                                                     00003810
                   MOVE WS-RATE TO VP-RATE                              00003820
               END-IF END-IF END-IF                                     00003830
             WHEN 026                                                   00003840
               MOVE 747 TO WS-MIN                                       00003850
               MOVE 37420 TO WS-MAX                                     00003860
               MOVE 0.4583 TO WS-RATE                                   00003870
               IF VP-STATE NOT = 'A'                                    00003880
                   MOVE 'VP0002' TO VP-RESULT                           00003890
               ELSE IF VP-CHANNEL NOT = 'S'                             00003900
                   MOVE 'VP0003' TO VP-RESULT                           00003910
               ELSE IF VP-AMOUNT < WS-MIN                               00003920
                    OR VP-AMOUNT > WS-MAX                               00003930
                   MOVE 'VP0004' TO VP-RESULT                           00003940
               ELSE                                                     00003950
                   MOVE WS-RATE TO VP-RATE                              00003960
               END-IF END-IF END-IF                                     00003970
             WHEN 027                                                   00003980
               MOVE 754 TO WS-MIN                                       00003990
               MOVE 37464 TO WS-MAX                                     00004000
               MOVE 0.4594 TO WS-RATE                                   00004010
               IF VP-STATE NOT = 'A'                                    00004020
                   MOVE 'VP0002' TO VP-RESULT                           00004030
               ELSE IF VP-CHANNEL NOT = 'T'                             00004040
                   MOVE 'VP0003' TO VP-RESULT                           00004050
               ELSE IF VP-AMOUNT < WS-MIN                               00004060
                    OR VP-AMOUNT > WS-MAX                               00004070
                   MOVE 'VP0004' TO VP-RESULT                           00004080
               ELSE                                                     00004090
                   MOVE WS-RATE TO VP-RATE                              00004100
               END-IF END-IF END-IF                                     00004110
             WHEN 028                                                   00004120
               MOVE 761 TO WS-MIN                                       00004130
               MOVE 37508 TO WS-MAX                                     00004140
               MOVE 0.4605 TO WS-RATE                                   00004150
               IF VP-STATE NOT = 'A'                                    00004160
                   MOVE 'VP0002' TO VP-RESULT                           00004170
               ELSE IF VP-CHANNEL NOT = 'D'                             00004180
                   MOVE 'VP0003' TO VP-RESULT                           00004190
               ELSE IF VP-AMOUNT < WS-MIN                               00004200
                    OR VP-AMOUNT > WS-MAX                               00004210
                   MOVE 'VP0004' TO VP-RESULT                           00004220
               ELSE                                                     00004230
                   MOVE WS-RATE TO VP-RATE                              00004240
               END-IF END-IF END-IF                                     00004250
             WHEN 029                                                   00004260
               MOVE 768 TO WS-MIN                                       00004270
               MOVE 37552 TO WS-MAX                                     00004280
               MOVE 0.4616 TO WS-RATE                                   00004290
               IF VP-STATE NOT = 'A'                                    00004300
                   MOVE 'VP0002' TO VP-RESULT                           00004310
               ELSE IF VP-CHANNEL NOT = 'S'                             00004320
                   MOVE 'VP0003' TO VP-RESULT                           00004330
               ELSE IF VP-AMOUNT < WS-MIN                               00004340
                    OR VP-AMOUNT > WS-MAX                               00004350
                   MOVE 'VP0004' TO VP-RESULT                           00004360
               ELSE                                                     00004370
                   MOVE WS-RATE TO VP-RATE                              00004380
               END-IF END-IF END-IF                                     00004390
             WHEN 030                                                   00004400
               MOVE 775 TO WS-MIN                                       00004410
               MOVE 37596 TO WS-MAX                                     00004420
               MOVE 0.4627 TO WS-RATE                                   00004430
               IF VP-STATE NOT = 'A'                                    00004440
                   MOVE 'VP0002' TO VP-RESULT                           00004450
               ELSE IF VP-CHANNEL NOT = 'T'                             00004460
                   MOVE 'VP0003' TO VP-RESULT                           00004470
               ELSE IF VP-AMOUNT < WS-MIN                               00004480
                    OR VP-AMOUNT > WS-MAX                               00004490
                   MOVE 'VP0004' TO VP-RESULT                           00004500
               ELSE                                                     00004510
                   MOVE WS-RATE TO VP-RATE                              00004520
               END-IF END-IF END-IF                                     00004530
             WHEN 031                                                   00004540
               MOVE 782 TO WS-MIN                                       00004550
               MOVE 37640 TO WS-MAX                                     00004560
               MOVE 0.4638 TO WS-RATE                                   00004570
               IF VP-STATE NOT = 'A'                                    00004580
                   MOVE 'VP0002' TO VP-RESULT                           00004590
               ELSE IF VP-CHANNEL NOT = 'D'                             00004600
                   MOVE 'VP0003' TO VP-RESULT                           00004610
               ELSE IF VP-AMOUNT < WS-MIN                               00004620
                    OR VP-AMOUNT > WS-MAX                               00004630
                   MOVE 'VP0004' TO VP-RESULT                           00004640
               ELSE                                                     00004650
                   MOVE WS-RATE TO VP-RATE                              00004660
               END-IF END-IF END-IF                                     00004670
             WHEN 032                                                   00004680
               MOVE 789 TO WS-MIN                                       00004690
               MOVE 37684 TO WS-MAX                                     00004700
               MOVE 0.4649 TO WS-RATE                                   00004710
               IF VP-STATE NOT = 'A'                                    00004720
                   MOVE 'VP0002' TO VP-RESULT                           00004730
               ELSE IF VP-CHANNEL NOT = 'S'                             00004740
                   MOVE 'VP0003' TO VP-RESULT                           00004750
               ELSE IF VP-AMOUNT < WS-MIN                               00004760
                    OR VP-AMOUNT > WS-MAX                               00004770
                   MOVE 'VP0004' TO VP-RESULT                           00004780
               ELSE                                                     00004790
                   MOVE WS-RATE TO VP-RATE                              00004800
               END-IF END-IF END-IF                                     00004810
             WHEN 033                                                   00004820
               MOVE 796 TO WS-MIN                                       00004830
               MOVE 37728 TO WS-MAX                                     00004840
               MOVE 0.4660 TO WS-RATE                                   00004850
               IF VP-STATE NOT = 'A'                                    00004860
                   MOVE 'VP0002' TO VP-RESULT                           00004870
               ELSE IF VP-CHANNEL NOT = 'T'                             00004880
                   MOVE 'VP0003' TO VP-RESULT                           00004890
               ELSE IF VP-AMOUNT < WS-MIN                               00004900
                    OR VP-AMOUNT > WS-MAX                               00004910
                   MOVE 'VP0004' TO VP-RESULT                           00004920
               ELSE                                                     00004930
                   MOVE WS-RATE TO VP-RATE                              00004940
               END-IF END-IF END-IF                                     00004950
             WHEN 034                                                   00004960
               MOVE 803 TO WS-MIN                                       00004970
               MOVE 37772 TO WS-MAX                                     00004980
               MOVE 0.4671 TO WS-RATE                                   00004990
               IF VP-STATE NOT = 'A'                                    00005000
                   MOVE 'VP0002' TO VP-RESULT                           00005010
               ELSE IF VP-CHANNEL NOT = 'D'                             00005020
                   MOVE 'VP0003' TO VP-RESULT                           00005030
               ELSE IF VP-AMOUNT < WS-MIN                               00005040
                    OR VP-AMOUNT > WS-MAX                               00005050
                   MOVE 'VP0004' TO VP-RESULT                           00005060
               ELSE                                                     00005070
                   MOVE WS-RATE TO VP-RATE                              00005080
               END-IF END-IF END-IF                                     00005090
             WHEN 035                                                   00005100
               MOVE 810 TO WS-MIN                                       00005110
               MOVE 37816 TO WS-MAX                                     00005120
               MOVE 0.4682 TO WS-RATE                                   00005130
               IF VP-STATE NOT = 'A'                                    00005140
                   MOVE 'VP0002' TO VP-RESULT                           00005150
               ELSE IF VP-CHANNEL NOT = 'S'                             00005160
                   MOVE 'VP0003' TO VP-RESULT                           00005170
               ELSE IF VP-AMOUNT < WS-MIN                               00005180
                    OR VP-AMOUNT > WS-MAX                               00005190
                   MOVE 'VP0004' TO VP-RESULT                           00005200
               ELSE                                                     00005210
                   MOVE WS-RATE TO VP-RATE                              00005220
               END-IF END-IF END-IF                                     00005230
             WHEN 036                                                   00005240
               MOVE 817 TO WS-MIN                                       00005250
               MOVE 37860 TO WS-MAX                                     00005260
               MOVE 0.4693 TO WS-RATE                                   00005270
               IF VP-STATE NOT = 'A'                                    00005280
                   MOVE 'VP0002' TO VP-RESULT                           00005290
               ELSE IF VP-CHANNEL NOT = 'T'                             00005300
                   MOVE 'VP0003' TO VP-RESULT                           00005310
               ELSE IF VP-AMOUNT < WS-MIN                               00005320
                    OR VP-AMOUNT > WS-MAX                               00005330
                   MOVE 'VP0004' TO VP-RESULT                           00005340
               ELSE                                                     00005350
                   MOVE WS-RATE TO VP-RATE                              00005360
               END-IF END-IF END-IF                                     00005370
             WHEN 037                                                   00005380
               MOVE 824 TO WS-MIN                                       00005390
               MOVE 37904 TO WS-MAX                                     00005400
               MOVE 0.4704 TO WS-RATE                                   00005410
               IF VP-STATE NOT = 'A'                                    00005420
                   MOVE 'VP0002' TO VP-RESULT                           00005430
               ELSE IF VP-CHANNEL NOT = 'D'                             00005440
                   MOVE 'VP0003' TO VP-RESULT                           00005450
               ELSE IF VP-AMOUNT < WS-MIN                               00005460
                    OR VP-AMOUNT > WS-MAX                               00005470
                   MOVE 'VP0004' TO VP-RESULT                           00005480
               ELSE                                                     00005490
                   MOVE WS-RATE TO VP-RATE                              00005500
               END-IF END-IF END-IF                                     00005510
             WHEN 038                                                   00005520
               MOVE 831 TO WS-MIN                                       00005530
               MOVE 37948 TO WS-MAX                                     00005540
               MOVE 0.4715 TO WS-RATE                                   00005550
               IF VP-STATE NOT = 'A'                                    00005560
                   MOVE 'VP0002' TO VP-RESULT                           00005570
               ELSE IF VP-CHANNEL NOT = 'S'                             00005580
                   MOVE 'VP0003' TO VP-RESULT                           00005590
               ELSE IF VP-AMOUNT < WS-MIN                               00005600
                    OR VP-AMOUNT > WS-MAX                               00005610
                   MOVE 'VP0004' TO VP-RESULT                           00005620
               ELSE                                                     00005630
                   MOVE WS-RATE TO VP-RATE                              00005640
               END-IF END-IF END-IF                                     00005650
             WHEN 039                                                   00005660
               MOVE 838 TO WS-MIN                                       00005670
               MOVE 37992 TO WS-MAX                                     00005680
               MOVE 0.4726 TO WS-RATE                                   00005690
               IF VP-STATE NOT = 'A'                                    00005700
                   MOVE 'VP0002' TO VP-RESULT                           00005710
               ELSE IF VP-CHANNEL NOT = 'T'                             00005720
                   MOVE 'VP0003' TO VP-RESULT                           00005730
               ELSE IF VP-AMOUNT < WS-MIN                               00005740
                    OR VP-AMOUNT > WS-MAX                               00005750
                   MOVE 'VP0004' TO VP-RESULT                           00005760
               ELSE                                                     00005770
                   MOVE WS-RATE TO VP-RATE                              00005780
               END-IF END-IF END-IF                                     00005790
             WHEN 040                                                   00005800
               MOVE 845 TO WS-MIN                                       00005810
               MOVE 38036 TO WS-MAX                                     00005820
               MOVE 0.4737 TO WS-RATE                                   00005830
               IF VP-STATE NOT = 'A'                                    00005840
                   MOVE 'VP0002' TO VP-RESULT                           00005850
               ELSE IF VP-CHANNEL NOT = 'D'                             00005860
                   MOVE 'VP0003' TO VP-RESULT                           00005870
               ELSE IF VP-AMOUNT < WS-MIN                               00005880
                    OR VP-AMOUNT > WS-MAX                               00005890
                   MOVE 'VP0004' TO VP-RESULT                           00005900
               ELSE                                                     00005910
                   MOVE WS-RATE TO VP-RATE                              00005920
               END-IF END-IF END-IF                                     00005930
             WHEN 041                                                   00005940
               MOVE 852 TO WS-MIN                                       00005950
               MOVE 38080 TO WS-MAX                                     00005960
               MOVE 0.4748 TO WS-RATE                                   00005970
               IF VP-STATE NOT = 'A'                                    00005980
                   MOVE 'VP0002' TO VP-RESULT                           00005990
               ELSE IF VP-CHANNEL NOT = 'S'                             00006000
                   MOVE 'VP0003' TO VP-RESULT                           00006010
               ELSE IF VP-AMOUNT < WS-MIN                               00006020
                    OR VP-AMOUNT > WS-MAX                               00006030
                   MOVE 'VP0004' TO VP-RESULT                           00006040
               ELSE                                                     00006050
                   MOVE WS-RATE TO VP-RATE                              00006060
               END-IF END-IF END-IF                                     00006070
             WHEN 042                                                   00006080
               MOVE 859 TO WS-MIN                                       00006090
               MOVE 38124 TO WS-MAX                                     00006100
               MOVE 0.4759 TO WS-RATE                                   00006110
               IF VP-STATE NOT = 'A'                                    00006120
                   MOVE 'VP0002' TO VP-RESULT                           00006130
               ELSE IF VP-CHANNEL NOT = 'T'                             00006140
                   MOVE 'VP0003' TO VP-RESULT                           00006150
               ELSE IF VP-AMOUNT < WS-MIN                               00006160
                    OR VP-AMOUNT > WS-MAX                               00006170
                   MOVE 'VP0004' TO VP-RESULT                           00006180
               ELSE                                                     00006190
                   MOVE WS-RATE TO VP-RATE                              00006200
               END-IF END-IF END-IF                                     00006210
             WHEN 043                                                   00006220
               MOVE 866 TO WS-MIN                                       00006230
               MOVE 38168 TO WS-MAX                                     00006240
               MOVE 0.4770 TO WS-RATE                                   00006250
               IF VP-STATE NOT = 'A'                                    00006260
                   MOVE 'VP0002' TO VP-RESULT                           00006270
               ELSE IF VP-CHANNEL NOT = 'D'                             00006280
                   MOVE 'VP0003' TO VP-RESULT                           00006290
               ELSE IF VP-AMOUNT < WS-MIN                               00006300
                    OR VP-AMOUNT > WS-MAX                               00006310
                   MOVE 'VP0004' TO VP-RESULT                           00006320
               ELSE                                                     00006330
                   MOVE WS-RATE TO VP-RATE                              00006340
               END-IF END-IF END-IF                                     00006350
             WHEN 044                                                   00006360
               MOVE 873 TO WS-MIN                                       00006370
               MOVE 38212 TO WS-MAX                                     00006380
               MOVE 0.4781 TO WS-RATE                                   00006390
               IF VP-STATE NOT = 'A'                                    00006400
                   MOVE 'VP0002' TO VP-RESULT                           00006410
               ELSE IF VP-CHANNEL NOT = 'S'                             00006420
                   MOVE 'VP0003' TO VP-RESULT                           00006430
               ELSE IF VP-AMOUNT < WS-MIN                               00006440
                    OR VP-AMOUNT > WS-MAX                               00006450
                   MOVE 'VP0004' TO VP-RESULT                           00006460
               ELSE                                                     00006470
                   MOVE WS-RATE TO VP-RATE                              00006480
               END-IF END-IF END-IF                                     00006490
             WHEN 045                                                   00006500
               MOVE 880 TO WS-MIN                                       00006510
               MOVE 38256 TO WS-MAX                                     00006520
               MOVE 0.4792 TO WS-RATE                                   00006530
               IF VP-STATE NOT = 'A'                                    00006540
                   MOVE 'VP0002' TO VP-RESULT                           00006550
               ELSE IF VP-CHANNEL NOT = 'T'                             00006560
                   MOVE 'VP0003' TO VP-RESULT                           00006570
               ELSE IF VP-AMOUNT < WS-MIN                               00006580
                    OR VP-AMOUNT > WS-MAX                               00006590
                   MOVE 'VP0004' TO VP-RESULT                           00006600
               ELSE                                                     00006610
                   MOVE WS-RATE TO VP-RATE                              00006620
               END-IF END-IF END-IF                                     00006630
             WHEN 046                                                   00006640
               MOVE 887 TO WS-MIN                                       00006650
               MOVE 38300 TO WS-MAX                                     00006660
               MOVE 0.4803 TO WS-RATE                                   00006670
               IF VP-STATE NOT = 'A'                                    00006680
                   MOVE 'VP0002' TO VP-RESULT                           00006690
               ELSE IF VP-CHANNEL NOT = 'D'                             00006700
                   MOVE 'VP0003' TO VP-RESULT                           00006710
               ELSE IF VP-AMOUNT < WS-MIN                               00006720
                    OR VP-AMOUNT > WS-MAX                               00006730
                   MOVE 'VP0004' TO VP-RESULT                           00006740
               ELSE                                                     00006750
                   MOVE WS-RATE TO VP-RATE                              00006760
               END-IF END-IF END-IF                                     00006770
             WHEN 047                                                   00006780
               MOVE 894 TO WS-MIN                                       00006790
               MOVE 38344 TO WS-MAX                                     00006800
               MOVE 0.4814 TO WS-RATE                                   00006810
               IF VP-STATE NOT = 'A'                                    00006820
                   MOVE 'VP0002' TO VP-RESULT                           00006830
               ELSE IF VP-CHANNEL NOT = 'S'                             00006840
                   MOVE 'VP0003' TO VP-RESULT                           00006850
               ELSE IF VP-AMOUNT < WS-MIN                               00006860
                    OR VP-AMOUNT > WS-MAX                               00006870
                   MOVE 'VP0004' TO VP-RESULT                           00006880
               ELSE                                                     00006890
                   MOVE WS-RATE TO VP-RATE                              00006900
               END-IF END-IF END-IF                                     00006910
             WHEN 048                                                   00006920
               MOVE 901 TO WS-MIN                                       00006930
               MOVE 38388 TO WS-MAX                                     00006940
               MOVE 0.4825 TO WS-RATE                                   00006950
               IF VP-STATE NOT = 'A'                                    00006960
                   MOVE 'VP0002' TO VP-RESULT                           00006970
               ELSE IF VP-CHANNEL NOT = 'T'                             00006980
                   MOVE 'VP0003' TO VP-RESULT                           00006990
               ELSE IF VP-AMOUNT < WS-MIN                               00007000
                    OR VP-AMOUNT > WS-MAX                               00007010
                   MOVE 'VP0004' TO VP-RESULT                           00007020
               ELSE                                                     00007030
                   MOVE WS-RATE TO VP-RATE                              00007040
               END-IF END-IF END-IF                                     00007050
             WHEN 049                                                   00007060
               MOVE 908 TO WS-MIN                                       00007070
               MOVE 38432 TO WS-MAX                                     00007080
               MOVE 0.4836 TO WS-RATE                                   00007090
               IF VP-STATE NOT = 'A'                                    00007100
                   MOVE 'VP0002' TO VP-RESULT                           00007110
               ELSE IF VP-CHANNEL NOT = 'D'                             00007120
                   MOVE 'VP0003' TO VP-RESULT                           00007130
               ELSE IF VP-AMOUNT < WS-MIN                               00007140
                    OR VP-AMOUNT > WS-MAX                               00007150
                   MOVE 'VP0004' TO VP-RESULT                           00007160
               ELSE                                                     00007170
                   MOVE WS-RATE TO VP-RATE                              00007180
               END-IF END-IF END-IF                                     00007190
             WHEN 050                                                   00007200
               MOVE 915 TO WS-MIN                                       00007210
               MOVE 38476 TO WS-MAX                                     00007220
               MOVE 0.4847 TO WS-RATE                                   00007230
               IF VP-STATE NOT = 'A'                                    00007240
                   MOVE 'VP0002' TO VP-RESULT                           00007250
               ELSE IF VP-CHANNEL NOT = 'S'                             00007260
                   MOVE 'VP0003' TO VP-RESULT                           00007270
               ELSE IF VP-AMOUNT < WS-MIN                               00007280
                    OR VP-AMOUNT > WS-MAX                               00007290
                   MOVE 'VP0004' TO VP-RESULT                           00007300
               ELSE                                                     00007310
                   MOVE WS-RATE TO VP-RATE                              00007320
               END-IF END-IF END-IF                                     00007330
             WHEN 051                                                   00007340
               MOVE 922 TO WS-MIN                                       00007350
               MOVE 38520 TO WS-MAX                                     00007360
               MOVE 0.4858 TO WS-RATE                                   00007370
               IF VP-STATE NOT = 'A'                                    00007380
                   MOVE 'VP0002' TO VP-RESULT                           00007390
               ELSE IF VP-CHANNEL NOT = 'T'                             00007400
                   MOVE 'VP0003' TO VP-RESULT                           00007410
               ELSE IF VP-AMOUNT < WS-MIN                               00007420
                    OR VP-AMOUNT > WS-MAX                               00007430
                   MOVE 'VP0004' TO VP-RESULT                           00007440
               ELSE                                                     00007450
                   MOVE WS-RATE TO VP-RATE                              00007460
               END-IF END-IF END-IF                                     00007470
             WHEN 052                                                   00007480
               MOVE 929 TO WS-MIN                                       00007490
               MOVE 38564 TO WS-MAX                                     00007500
               MOVE 0.4869 TO WS-RATE                                   00007510
               IF VP-STATE NOT = 'A'                                    00007520
                   MOVE 'VP0002' TO VP-RESULT                           00007530
               ELSE IF VP-CHANNEL NOT = 'D'                             00007540
                   MOVE 'VP0003' TO VP-RESULT                           00007550
               ELSE IF VP-AMOUNT < WS-MIN                               00007560
                    OR VP-AMOUNT > WS-MAX                               00007570
                   MOVE 'VP0004' TO VP-RESULT                           00007580
               ELSE                                                     00007590
                   MOVE WS-RATE TO VP-RATE                              00007600
               END-IF END-IF END-IF                                     00007610
             WHEN 053                                                   00007620
               MOVE 936 TO WS-MIN                                       00007630
               MOVE 38608 TO WS-MAX                                     00007640
               MOVE 0.4880 TO WS-RATE                                   00007650
               IF VP-STATE NOT = 'A'                                    00007660
                   MOVE 'VP0002' TO VP-RESULT                           00007670
               ELSE IF VP-CHANNEL NOT = 'S'                             00007680
                   MOVE 'VP0003' TO VP-RESULT                           00007690
               ELSE IF VP-AMOUNT < WS-MIN                               00007700
                    OR VP-AMOUNT > WS-MAX                               00007710
                   MOVE 'VP0004' TO VP-RESULT                           00007720
               ELSE                                                     00007730
                   MOVE WS-RATE TO VP-RATE                              00007740
               END-IF END-IF END-IF                                     00007750
             WHEN 054                                                   00007760
               MOVE 943 TO WS-MIN                                       00007770
               MOVE 38652 TO WS-MAX                                     00007780
               MOVE 0.4891 TO WS-RATE                                   00007790
               IF VP-STATE NOT = 'A'                                    00007800
                   MOVE 'VP0002' TO VP-RESULT                           00007810
               ELSE IF VP-CHANNEL NOT = 'T'                             00007820
                   MOVE 'VP0003' TO VP-RESULT                           00007830
               ELSE IF VP-AMOUNT < WS-MIN                               00007840
                    OR VP-AMOUNT > WS-MAX                               00007850
                   MOVE 'VP0004' TO VP-RESULT                           00007860
               ELSE                                                     00007870
                   MOVE WS-RATE TO VP-RATE                              00007880
               END-IF END-IF END-IF                                     00007890
             WHEN 055                                                   00007900
               MOVE 950 TO WS-MIN                                       00007910
               MOVE 38696 TO WS-MAX                                     00007920
               MOVE 0.4902 TO WS-RATE                                   00007930
               IF VP-STATE NOT = 'A'                                    00007940
                   MOVE 'VP0002' TO VP-RESULT                           00007950
               ELSE IF VP-CHANNEL NOT = 'D'                             00007960
                   MOVE 'VP0003' TO VP-RESULT                           00007970
               ELSE IF VP-AMOUNT < WS-MIN                               00007980
                    OR VP-AMOUNT > WS-MAX                               00007990
                   MOVE 'VP0004' TO VP-RESULT                           00008000
               ELSE                                                     00008010
                   MOVE WS-RATE TO VP-RATE                              00008020
               END-IF END-IF END-IF                                     00008030
             WHEN 056                                                   00008040
               MOVE 957 TO WS-MIN                                       00008050
               MOVE 38740 TO WS-MAX                                     00008060
               MOVE 0.4913 TO WS-RATE                                   00008070
               IF VP-STATE NOT = 'A'                                    00008080
                   MOVE 'VP0002' TO VP-RESULT                           00008090
               ELSE IF VP-CHANNEL NOT = 'S'                             00008100
                   MOVE 'VP0003' TO VP-RESULT                           00008110
               ELSE IF VP-AMOUNT < WS-MIN                               00008120
                    OR VP-AMOUNT > WS-MAX                               00008130
                   MOVE 'VP0004' TO VP-RESULT                           00008140
               ELSE                                                     00008150
                   MOVE WS-RATE TO VP-RATE                              00008160
               END-IF END-IF END-IF                                     00008170
             WHEN 057                                                   00008180
               MOVE 964 TO WS-MIN                                       00008190
               MOVE 38784 TO WS-MAX                                     00008200
               MOVE 0.4924 TO WS-RATE                                   00008210
               IF VP-STATE NOT = 'A'                                    00008220
                   MOVE 'VP0002' TO VP-RESULT                           00008230
               ELSE IF VP-CHANNEL NOT = 'T'                             00008240
                   MOVE 'VP0003' TO VP-RESULT                           00008250
               ELSE IF VP-AMOUNT < WS-MIN                               00008260
                    OR VP-AMOUNT > WS-MAX                               00008270
                   MOVE 'VP0004' TO VP-RESULT                           00008280
               ELSE                                                     00008290
                   MOVE WS-RATE TO VP-RATE                              00008300
               END-IF END-IF END-IF                                     00008310
             WHEN 058                                                   00008320
               MOVE 971 TO WS-MIN                                       00008330
               MOVE 38828 TO WS-MAX                                     00008340
               MOVE 0.4935 TO WS-RATE                                   00008350
               IF VP-STATE NOT = 'A'                                    00008360
                   MOVE 'VP0002' TO VP-RESULT                           00008370
               ELSE IF VP-CHANNEL NOT = 'D'                             00008380
                   MOVE 'VP0003' TO VP-RESULT                           00008390
               ELSE IF VP-AMOUNT < WS-MIN                               00008400
                    OR VP-AMOUNT > WS-MAX                               00008410
                   MOVE 'VP0004' TO VP-RESULT                           00008420
               ELSE                                                     00008430
                   MOVE WS-RATE TO VP-RATE                              00008440
               END-IF END-IF END-IF                                     00008450
             WHEN 059                                                   00008460
               MOVE 978 TO WS-MIN                                       00008470
               MOVE 38872 TO WS-MAX                                     00008480
               MOVE 0.4946 TO WS-RATE                                   00008490
               IF VP-STATE NOT = 'A'                                    00008500
                   MOVE 'VP0002' TO VP-RESULT                           00008510
               ELSE IF VP-CHANNEL NOT = 'S'                             00008520
                   MOVE 'VP0003' TO VP-RESULT                           00008530
               ELSE IF VP-AMOUNT < WS-MIN                               00008540
                    OR VP-AMOUNT > WS-MAX                               00008550
                   MOVE 'VP0004' TO VP-RESULT                           00008560
               ELSE                                                     00008570
                   MOVE WS-RATE TO VP-RATE                              00008580
               END-IF END-IF END-IF                                     00008590
             WHEN 060                                                   00008600
               MOVE 985 TO WS-MIN                                       00008610
               MOVE 38916 TO WS-MAX                                     00008620
               MOVE 0.4957 TO WS-RATE                                   00008630
               IF VP-STATE NOT = 'A'                                    00008640
                   MOVE 'VP0002' TO VP-RESULT                           00008650
               ELSE IF VP-CHANNEL NOT = 'T'                             00008660
                   MOVE 'VP0003' TO VP-RESULT                           00008670
               ELSE IF VP-AMOUNT < WS-MIN                               00008680
                    OR VP-AMOUNT > WS-MAX                               00008690
                   MOVE 'VP0004' TO VP-RESULT                           00008700
               ELSE                                                     00008710
                   MOVE WS-RATE TO VP-RATE                              00008720
               END-IF END-IF END-IF                                     00008730
             WHEN 061                                                   00008740
               MOVE 992 TO WS-MIN                                       00008750
               MOVE 38960 TO WS-MAX                                     00008760
               MOVE 0.4968 TO WS-RATE                                   00008770
               IF VP-STATE NOT = 'A'                                    00008780
                   MOVE 'VP0002' TO VP-RESULT                           00008790
               ELSE IF VP-CHANNEL NOT = 'D'                             00008800
                   MOVE 'VP0003' TO VP-RESULT                           00008810
               ELSE IF VP-AMOUNT < WS-MIN                               00008820
                    OR VP-AMOUNT > WS-MAX                               00008830
                   MOVE 'VP0004' TO VP-RESULT                           00008840
               ELSE                                                     00008850
                   MOVE WS-RATE TO VP-RATE                              00008860
               END-IF END-IF END-IF                                     00008870
             WHEN 062                                                   00008880
               MOVE 999 TO WS-MIN                                       00008890
               MOVE 39004 TO WS-MAX                                     00008900
               MOVE 0.4979 TO WS-RATE                                   00008910
               IF VP-STATE NOT = 'A'                                    00008920
                   MOVE 'VP0002' TO VP-RESULT                           00008930
               ELSE IF VP-CHANNEL NOT = 'S'                             00008940
                   MOVE 'VP0003' TO VP-RESULT                           00008950
               ELSE IF VP-AMOUNT < WS-MIN                               00008960
                    OR VP-AMOUNT > WS-MAX                               00008970
                   MOVE 'VP0004' TO VP-RESULT                           00008980
               ELSE                                                     00008990
                   MOVE WS-RATE TO VP-RATE                              00009000
               END-IF END-IF END-IF                                     00009010
             WHEN 063                                                   00009020
               MOVE 6 TO WS-MIN                                         00009030
               MOVE 38048 TO WS-MAX                                     00009040
               MOVE 0.4990 TO WS-RATE                                   00009050
               IF VP-STATE NOT = 'A'                                    00009060
                   MOVE 'VP0002' TO VP-RESULT                           00009070
               ELSE IF VP-CHANNEL NOT = 'T'                             00009080
                   MOVE 'VP0003' TO VP-RESULT                           00009090
               ELSE IF VP-AMOUNT < WS-MIN                               00009100
                    OR VP-AMOUNT > WS-MAX                               00009110
                   MOVE 'VP0004' TO VP-RESULT                           00009120
               ELSE                                                     00009130
                   MOVE WS-RATE TO VP-RATE                              00009140
               END-IF END-IF END-IF                                     00009150
             WHEN 064                                                   00009160
               MOVE 13 TO WS-MIN                                        00009170
               MOVE 38092 TO WS-MAX                                     00009180
               MOVE 0.0001 TO WS-RATE                                   00009190
               IF VP-STATE NOT = 'A'                                    00009200
                   MOVE 'VP0002' TO VP-RESULT                           00009210
               ELSE IF VP-CHANNEL NOT = 'D'                             00009220
                   MOVE 'VP0003' TO VP-RESULT                           00009230
               ELSE IF VP-AMOUNT < WS-MIN                               00009240
                    OR VP-AMOUNT > WS-MAX                               00009250
                   MOVE 'VP0004' TO VP-RESULT                           00009260
               ELSE                                                     00009270
                   MOVE WS-RATE TO VP-RATE                              00009280
               END-IF END-IF END-IF                                     00009290
             WHEN 065                                                   00009300
               MOVE 20 TO WS-MIN                                        00009310
               MOVE 38136 TO WS-MAX                                     00009320
               MOVE 0.0012 TO WS-RATE                                   00009330
               IF VP-STATE NOT = 'A'                                    00009340
                   MOVE 'VP0002' TO VP-RESULT                           00009350
               ELSE IF VP-CHANNEL NOT = 'S'                             00009360
                   MOVE 'VP0003' TO VP-RESULT                           00009370
               ELSE IF VP-AMOUNT < WS-MIN                               00009380
                    OR VP-AMOUNT > WS-MAX                               00009390
                   MOVE 'VP0004' TO VP-RESULT                           00009400
               ELSE                                                     00009410
                   MOVE WS-RATE TO VP-RATE                              00009420
               END-IF END-IF END-IF                                     00009430
             WHEN 066                                                   00009440
               MOVE 27 TO WS-MIN                                        00009450
               MOVE 38180 TO WS-MAX                                     00009460
               MOVE 0.0023 TO WS-RATE                                   00009470
               IF VP-STATE NOT = 'A'                                    00009480
                   MOVE 'VP0002' TO VP-RESULT                           00009490
               ELSE IF VP-CHANNEL NOT = 'T'                             00009500
                   MOVE 'VP0003' TO VP-RESULT                           00009510
               ELSE IF VP-AMOUNT < WS-MIN                               00009520
                    OR VP-AMOUNT > WS-MAX                               00009530
                   MOVE 'VP0004' TO VP-RESULT                           00009540
               ELSE                                                     00009550
                   MOVE WS-RATE TO VP-RATE                              00009560
               END-IF END-IF END-IF                                     00009570
             WHEN 067                                                   00009580
               MOVE 34 TO WS-MIN                                        00009590
               MOVE 38224 TO WS-MAX                                     00009600
               MOVE 0.0034 TO WS-RATE                                   00009610
               IF VP-STATE NOT = 'A'                                    00009620
                   MOVE 'VP0002' TO VP-RESULT                           00009630
               ELSE IF VP-CHANNEL NOT = 'D'                             00009640
                   MOVE 'VP0003' TO VP-RESULT                           00009650
               ELSE IF VP-AMOUNT < WS-MIN                               00009660
                    OR VP-AMOUNT > WS-MAX                               00009670
                   MOVE 'VP0004' TO VP-RESULT                           00009680
               ELSE                                                     00009690
                   MOVE WS-RATE TO VP-RATE                              00009700
               END-IF END-IF END-IF                                     00009710
             WHEN 068                                                   00009720
               MOVE 41 TO WS-MIN                                        00009730
               MOVE 38268 TO WS-MAX                                     00009740
               MOVE 0.0045 TO WS-RATE                                   00009750
               IF VP-STATE NOT = 'A'                                    00009760
                   MOVE 'VP0002' TO VP-RESULT                           00009770
               ELSE IF VP-CHANNEL NOT = 'S'                             00009780
                   MOVE 'VP0003' TO VP-RESULT                           00009790
               ELSE IF VP-AMOUNT < WS-MIN                               00009800
                    OR VP-AMOUNT > WS-MAX                               00009810
                   MOVE 'VP0004' TO VP-RESULT                           00009820
               ELSE                                                     00009830
                   MOVE WS-RATE TO VP-RATE                              00009840
               END-IF END-IF END-IF                                     00009850
             WHEN 069                                                   00009860
               MOVE 48 TO WS-MIN                                        00009870
               MOVE 38312 TO WS-MAX                                     00009880
               MOVE 0.0056 TO WS-RATE                                   00009890
               IF VP-STATE NOT = 'A'                                    00009900
                   MOVE 'VP0002' TO VP-RESULT                           00009910
               ELSE IF VP-CHANNEL NOT = 'T'                             00009920
                   MOVE 'VP0003' TO VP-RESULT                           00009930
               ELSE IF VP-AMOUNT < WS-MIN                               00009940
                    OR VP-AMOUNT > WS-MAX                               00009950
                   MOVE 'VP0004' TO VP-RESULT                           00009960
               ELSE                                                     00009970
                   MOVE WS-RATE TO VP-RATE                              00009980
               END-IF END-IF END-IF                                     00009990
             WHEN 070                                                   00010000
               MOVE 55 TO WS-MIN                                        00010010
               MOVE 38356 TO WS-MAX                                     00010020
               MOVE 0.0067 TO WS-RATE                                   00010030
               IF VP-STATE NOT = 'A'                                    00010040
                   MOVE 'VP0002' TO VP-RESULT                           00010050
               ELSE IF VP-CHANNEL NOT = 'D'                             00010060
                   MOVE 'VP0003' TO VP-RESULT                           00010070
               ELSE IF VP-AMOUNT < WS-MIN                               00010080
                    OR VP-AMOUNT > WS-MAX                               00010090
                   MOVE 'VP0004' TO VP-RESULT                           00010100
               ELSE                                                     00010110
                   MOVE WS-RATE TO VP-RATE                              00010120
               END-IF END-IF END-IF                                     00010130
             WHEN 071                                                   00010140
               MOVE 62 TO WS-MIN                                        00010150
               MOVE 38400 TO WS-MAX                                     00010160
               MOVE 0.0078 TO WS-RATE                                   00010170
               IF VP-STATE NOT = 'A'                                    00010180
                   MOVE 'VP0002' TO VP-RESULT                           00010190
               ELSE IF VP-CHANNEL NOT = 'S'                             00010200
                   MOVE 'VP0003' TO VP-RESULT                           00010210
               ELSE IF VP-AMOUNT < WS-MIN                               00010220
                    OR VP-AMOUNT > WS-MAX                               00010230
                   MOVE 'VP0004' TO VP-RESULT                           00010240
               ELSE                                                     00010250
                   MOVE WS-RATE TO VP-RATE                              00010260
               END-IF END-IF END-IF                                     00010270
             WHEN 072                                                   00010280
               MOVE 69 TO WS-MIN                                        00010290
               MOVE 38444 TO WS-MAX                                     00010300
               MOVE 0.0089 TO WS-RATE                                   00010310
               IF VP-STATE NOT = 'A'                                    00010320
                   MOVE 'VP0002' TO VP-RESULT                           00010330
               ELSE IF VP-CHANNEL NOT = 'T'                             00010340
                   MOVE 'VP0003' TO VP-RESULT                           00010350
               ELSE IF VP-AMOUNT < WS-MIN                               00010360
                    OR VP-AMOUNT > WS-MAX                               00010370
                   MOVE 'VP0004' TO VP-RESULT                           00010380
               ELSE                                                     00010390
                   MOVE WS-RATE TO VP-RATE                              00010400
               END-IF END-IF END-IF                                     00010410
             WHEN 073                                                   00010420
               MOVE 76 TO WS-MIN                                        00010430
               MOVE 38488 TO WS-MAX                                     00010440
               MOVE 0.0100 TO WS-RATE                                   00010450
               IF VP-STATE NOT = 'A'                                    00010460
                   MOVE 'VP0002' TO VP-RESULT                           00010470
               ELSE IF VP-CHANNEL NOT = 'D'                             00010480
                   MOVE 'VP0003' TO VP-RESULT                           00010490
               ELSE IF VP-AMOUNT < WS-MIN                               00010500
                    OR VP-AMOUNT > WS-MAX                               00010510
                   MOVE 'VP0004' TO VP-RESULT                           00010520
               ELSE                                                     00010530
                   MOVE WS-RATE TO VP-RATE                              00010540
               END-IF END-IF END-IF                                     00010550
             WHEN 074                                                   00010560
               MOVE 83 TO WS-MIN                                        00010570
               MOVE 38532 TO WS-MAX                                     00010580
               MOVE 0.0111 TO WS-RATE                                   00010590
               IF VP-STATE NOT = 'A'                                    00010600
                   MOVE 'VP0002' TO VP-RESULT                           00010610
               ELSE IF VP-CHANNEL NOT = 'S'                             00010620
                   MOVE 'VP0003' TO VP-RESULT                           00010630
               ELSE IF VP-AMOUNT < WS-MIN                               00010640
                    OR VP-AMOUNT > WS-MAX                               00010650
                   MOVE 'VP0004' TO VP-RESULT                           00010660
               ELSE                                                     00010670
                   MOVE WS-RATE TO VP-RATE                              00010680
               END-IF END-IF END-IF                                     00010690
             WHEN 075                                                   00010700
               MOVE 90 TO WS-MIN                                        00010710
               MOVE 38576 TO WS-MAX                                     00010720
               MOVE 0.0122 TO WS-RATE                                   00010730
               IF VP-STATE NOT = 'A'                                    00010740
                   MOVE 'VP0002' TO VP-RESULT                           00010750
               ELSE IF VP-CHANNEL NOT = 'T'                             00010760
                   MOVE 'VP0003' TO VP-RESULT                           00010770
               ELSE IF VP-AMOUNT < WS-MIN                               00010780
                    OR VP-AMOUNT > WS-MAX                               00010790
                   MOVE 'VP0004' TO VP-RESULT                           00010800
               ELSE                                                     00010810
                   MOVE WS-RATE TO VP-RATE                              00010820
               END-IF END-IF END-IF                                     00010830
             WHEN 076                                                   00010840
               MOVE 97 TO WS-MIN                                        00010850
               MOVE 38620 TO WS-MAX                                     00010860
               MOVE 0.0133 TO WS-RATE                                   00010870
               IF VP-STATE NOT = 'A'                                    00010880
                   MOVE 'VP0002' TO VP-RESULT                           00010890
               ELSE IF VP-CHANNEL NOT = 'D'                             00010900
                   MOVE 'VP0003' TO VP-RESULT                           00010910
               ELSE IF VP-AMOUNT < WS-MIN                               00010920
                    OR VP-AMOUNT > WS-MAX                               00010930
                   MOVE 'VP0004' TO VP-RESULT                           00010940
               ELSE                                                     00010950
                   MOVE WS-RATE TO VP-RATE                              00010960
               END-IF END-IF END-IF                                     00010970
             WHEN 077                                                   00010980
               MOVE 104 TO WS-MIN                                       00010990
               MOVE 38664 TO WS-MAX                                     00011000
               MOVE 0.0144 TO WS-RATE                                   00011010
               IF VP-STATE NOT = 'A'                                    00011020
                   MOVE 'VP0002' TO VP-RESULT                           00011030
               ELSE IF VP-CHANNEL NOT = 'S'                             00011040
                   MOVE 'VP0003' TO VP-RESULT                           00011050
               ELSE IF VP-AMOUNT < WS-MIN                               00011060
                    OR VP-AMOUNT > WS-MAX                               00011070
                   MOVE 'VP0004' TO VP-RESULT                           00011080
               ELSE                                                     00011090
                   MOVE WS-RATE TO VP-RATE                              00011100
               END-IF END-IF END-IF                                     00011110
             WHEN 078                                                   00011120
               MOVE 111 TO WS-MIN                                       00011130
               MOVE 38708 TO WS-MAX                                     00011140
               MOVE 0.0155 TO WS-RATE                                   00011150
               IF VP-STATE NOT = 'A'                                    00011160
                   MOVE 'VP0002' TO VP-RESULT                           00011170
               ELSE IF VP-CHANNEL NOT = 'T'                             00011180
                   MOVE 'VP0003' TO VP-RESULT                           00011190
               ELSE IF VP-AMOUNT < WS-MIN                               00011200
                    OR VP-AMOUNT > WS-MAX                               00011210
                   MOVE 'VP0004' TO VP-RESULT                           00011220
               ELSE                                                     00011230
                   MOVE WS-RATE TO VP-RATE                              00011240
               END-IF END-IF END-IF                                     00011250
             WHEN 079                                                   00011260
               MOVE 118 TO WS-MIN                                       00011270
               MOVE 38752 TO WS-MAX                                     00011280
               MOVE 0.0166 TO WS-RATE                                   00011290
               IF VP-STATE NOT = 'A'                                    00011300
                   MOVE 'VP0002' TO VP-RESULT                           00011310
               ELSE IF VP-CHANNEL NOT = 'D'                             00011320
                   MOVE 'VP0003' TO VP-RESULT                           00011330
               ELSE IF VP-AMOUNT < WS-MIN                               00011340
                    OR VP-AMOUNT > WS-MAX                               00011350
                   MOVE 'VP0004' TO VP-RESULT                           00011360
               ELSE                                                     00011370
                   MOVE WS-RATE TO VP-RATE                              00011380
               END-IF END-IF END-IF                                     00011390
             WHEN 080                                                   00011400
               MOVE 125 TO WS-MIN                                       00011410
               MOVE 38796 TO WS-MAX                                     00011420
               MOVE 0.0177 TO WS-RATE                                   00011430
               IF VP-STATE NOT = 'A'                                    00011440
                   MOVE 'VP0002' TO VP-RESULT                           00011450
               ELSE IF VP-CHANNEL NOT = 'S'                             00011460
                   MOVE 'VP0003' TO VP-RESULT                           00011470
               ELSE IF VP-AMOUNT < WS-MIN                               00011480
                    OR VP-AMOUNT > WS-MAX                               00011490
                   MOVE 'VP0004' TO VP-RESULT                           00011500
               ELSE                                                     00011510
                   MOVE WS-RATE TO VP-RATE                              00011520
               END-IF END-IF END-IF                                     00011530
             WHEN 081                                                   00011540
               MOVE 132 TO WS-MIN                                       00011550
               MOVE 38840 TO WS-MAX                                     00011560
               MOVE 0.0188 TO WS-RATE                                   00011570
               IF VP-STATE NOT = 'A'                                    00011580
                   MOVE 'VP0002' TO VP-RESULT                           00011590
               ELSE IF VP-CHANNEL NOT = 'T'                             00011600
                   MOVE 'VP0003' TO VP-RESULT                           00011610
               ELSE IF VP-AMOUNT < WS-MIN                               00011620
                    OR VP-AMOUNT > WS-MAX                               00011630
                   MOVE 'VP0004' TO VP-RESULT                           00011640
               ELSE                                                     00011650
                   MOVE WS-RATE TO VP-RATE                              00011660
               END-IF END-IF END-IF                                     00011670
             WHEN 082                                                   00011680
               MOVE 139 TO WS-MIN                                       00011690
               MOVE 38884 TO WS-MAX                                     00011700
               MOVE 0.0199 TO WS-RATE                                   00011710
               IF VP-STATE NOT = 'A'                                    00011720
                   MOVE 'VP0002' TO VP-RESULT                           00011730
               ELSE IF VP-CHANNEL NOT = 'D'                             00011740
                   MOVE 'VP0003' TO VP-RESULT                           00011750
               ELSE IF VP-AMOUNT < WS-MIN                               00011760
                    OR VP-AMOUNT > WS-MAX                               00011770
                   MOVE 'VP0004' TO VP-RESULT                           00011780
               ELSE                                                     00011790
                   MOVE WS-RATE TO VP-RATE                              00011800
               END-IF END-IF END-IF                                     00011810
             WHEN 083                                                   00011820
               MOVE 146 TO WS-MIN                                       00011830
               MOVE 38928 TO WS-MAX                                     00011840
               MOVE 0.0210 TO WS-RATE                                   00011850
               IF VP-STATE NOT = 'A'                                    00011860
                   MOVE 'VP0002' TO VP-RESULT                           00011870
               ELSE IF VP-CHANNEL NOT = 'S'                             00011880
                   MOVE 'VP0003' TO VP-RESULT                           00011890
               ELSE IF VP-AMOUNT < WS-MIN                               00011900
                    OR VP-AMOUNT > WS-MAX                               00011910
                   MOVE 'VP0004' TO VP-RESULT                           00011920
               ELSE                                                     00011930
                   MOVE WS-RATE TO VP-RATE                              00011940
               END-IF END-IF END-IF                                     00011950
             WHEN 084                                                   00011960
               MOVE 153 TO WS-MIN                                       00011970
               MOVE 38972 TO WS-MAX                                     00011980
               MOVE 0.0221 TO WS-RATE                                   00011990
               IF VP-STATE NOT = 'A'                                    00012000
                   MOVE 'VP0002' TO VP-RESULT                           00012010
               ELSE IF VP-CHANNEL NOT = 'T'                             00012020
                   MOVE 'VP0003' TO VP-RESULT                           00012030
               ELSE IF VP-AMOUNT < WS-MIN                               00012040
                    OR VP-AMOUNT > WS-MAX                               00012050
                   MOVE 'VP0004' TO VP-RESULT                           00012060
               ELSE                                                     00012070
                   MOVE WS-RATE TO VP-RATE                              00012080
               END-IF END-IF END-IF                                     00012090
             WHEN 085                                                   00012100
               MOVE 160 TO WS-MIN                                       00012110
               MOVE 39016 TO WS-MAX                                     00012120
               MOVE 0.0232 TO WS-RATE                                   00012130
               IF VP-STATE NOT = 'A'                                    00012140
                   MOVE 'VP0002' TO VP-RESULT                           00012150
               ELSE IF VP-CHANNEL NOT = 'D'                             00012160
                   MOVE 'VP0003' TO VP-RESULT                           00012170
               ELSE IF VP-AMOUNT < WS-MIN                               00012180
                    OR VP-AMOUNT > WS-MAX                               00012190
                   MOVE 'VP0004' TO VP-RESULT                           00012200
               ELSE                                                     00012210
                   MOVE WS-RATE TO VP-RATE                              00012220
               END-IF END-IF END-IF                                     00012230
             WHEN 086                                                   00012240
               MOVE 167 TO WS-MIN                                       00012250
               MOVE 39060 TO WS-MAX                                     00012260
               MOVE 0.0243 TO WS-RATE                                   00012270
               IF VP-STATE NOT = 'A'                                    00012280
                   MOVE 'VP0002' TO VP-RESULT                           00012290
               ELSE IF VP-CHANNEL NOT = 'S'                             00012300
                   MOVE 'VP0003' TO VP-RESULT                           00012310
               ELSE IF VP-AMOUNT < WS-MIN                               00012320
                    OR VP-AMOUNT > WS-MAX                               00012330
                   MOVE 'VP0004' TO VP-RESULT                           00012340
               ELSE                                                     00012350
                   MOVE WS-RATE TO VP-RATE                              00012360
               END-IF END-IF END-IF                                     00012370
             WHEN 087                                                   00012380
               MOVE 174 TO WS-MIN                                       00012390
               MOVE 39104 TO WS-MAX                                     00012400
               MOVE 0.0254 TO WS-RATE                                   00012410
               IF VP-STATE NOT = 'A'                                    00012420
                   MOVE 'VP0002' TO VP-RESULT                           00012430
               ELSE IF VP-CHANNEL NOT = 'T'                             00012440
                   MOVE 'VP0003' TO VP-RESULT                           00012450
               ELSE IF VP-AMOUNT < WS-MIN                               00012460
                    OR VP-AMOUNT > WS-MAX                               00012470
                   MOVE 'VP0004' TO VP-RESULT                           00012480
               ELSE                                                     00012490
                   MOVE WS-RATE TO VP-RATE                              00012500
               END-IF END-IF END-IF                                     00012510
             WHEN 088                                                   00012520
               MOVE 181 TO WS-MIN                                       00012530
               MOVE 39148 TO WS-MAX                                     00012540
               MOVE 0.0265 TO WS-RATE                                   00012550
               IF VP-STATE NOT = 'A'                                    00012560
                   MOVE 'VP0002' TO VP-RESULT                           00012570
               ELSE IF VP-CHANNEL NOT = 'D'                             00012580
                   MOVE 'VP0003' TO VP-RESULT                           00012590
               ELSE IF VP-AMOUNT < WS-MIN                               00012600
                    OR VP-AMOUNT > WS-MAX                               00012610
                   MOVE 'VP0004' TO VP-RESULT                           00012620
               ELSE                                                     00012630
                   MOVE WS-RATE TO VP-RATE                              00012640
               END-IF END-IF END-IF                                     00012650
             WHEN 089                                                   00012660
               MOVE 188 TO WS-MIN                                       00012670
               MOVE 39192 TO WS-MAX                                     00012680
               MOVE 0.0276 TO WS-RATE                                   00012690
               IF VP-STATE NOT = 'A'                                    00012700
                   MOVE 'VP0002' TO VP-RESULT                           00012710
               ELSE IF VP-CHANNEL NOT = 'S'                             00012720
                   MOVE 'VP0003' TO VP-RESULT                           00012730
               ELSE IF VP-AMOUNT < WS-MIN                               00012740
                    OR VP-AMOUNT > WS-MAX                               00012750
                   MOVE 'VP0004' TO VP-RESULT                           00012760
               ELSE                                                     00012770
                   MOVE WS-RATE TO VP-RATE                              00012780
               END-IF END-IF END-IF                                     00012790
             WHEN 090                                                   00012800
               MOVE 195 TO WS-MIN                                       00012810
               MOVE 39236 TO WS-MAX                                     00012820
               MOVE 0.0287 TO WS-RATE                                   00012830
               IF VP-STATE NOT = 'A'                                    00012840
                   MOVE 'VP0002' TO VP-RESULT                           00012850
               ELSE IF VP-CHANNEL NOT = 'T'                             00012860
                   MOVE 'VP0003' TO VP-RESULT                           00012870
               ELSE IF VP-AMOUNT < WS-MIN                               00012880
                    OR VP-AMOUNT > WS-MAX                               00012890
                   MOVE 'VP0004' TO VP-RESULT                           00012900
               ELSE                                                     00012910
                   MOVE WS-RATE TO VP-RATE                              00012920
               END-IF END-IF END-IF                                     00012930
             WHEN 091                                                   00012940
               MOVE 202 TO WS-MIN                                       00012950
               MOVE 39280 TO WS-MAX                                     00012960
               MOVE 0.0298 TO WS-RATE                                   00012970
               IF VP-STATE NOT = 'A'                                    00012980
                   MOVE 'VP0002' TO VP-RESULT                           00012990
               ELSE IF VP-CHANNEL NOT = 'D'                             00013000
                   MOVE 'VP0003' TO VP-RESULT                           00013010
               ELSE IF VP-AMOUNT < WS-MIN                               00013020
                    OR VP-AMOUNT > WS-MAX                               00013030
                   MOVE 'VP0004' TO VP-RESULT                           00013040
               ELSE                                                     00013050
                   MOVE WS-RATE TO VP-RATE                              00013060
               END-IF END-IF END-IF                                     00013070
             WHEN 092                                                   00013080
               MOVE 209 TO WS-MIN                                       00013090
               MOVE 39324 TO WS-MAX                                     00013100
               MOVE 0.0309 TO WS-RATE                                   00013110
               IF VP-STATE NOT = 'A'                                    00013120
                   MOVE 'VP0002' TO VP-RESULT                           00013130
               ELSE IF VP-CHANNEL NOT = 'S'                             00013140
                   MOVE 'VP0003' TO VP-RESULT                           00013150
               ELSE IF VP-AMOUNT < WS-MIN                               00013160
                    OR VP-AMOUNT > WS-MAX                               00013170
                   MOVE 'VP0004' TO VP-RESULT                           00013180
               ELSE                                                     00013190
                   MOVE WS-RATE TO VP-RATE                              00013200
               END-IF END-IF END-IF                                     00013210
             WHEN 093                                                   00013220
               MOVE 216 TO WS-MIN                                       00013230
               MOVE 39368 TO WS-MAX                                     00013240
               MOVE 0.0320 TO WS-RATE                                   00013250
               IF VP-STATE NOT = 'A'                                    00013260
                   MOVE 'VP0002' TO VP-RESULT                           00013270
               ELSE IF VP-CHANNEL NOT = 'T'                             00013280
                   MOVE 'VP0003' TO VP-RESULT                           00013290
               ELSE IF VP-AMOUNT < WS-MIN                               00013300
                    OR VP-AMOUNT > WS-MAX                               00013310
                   MOVE 'VP0004' TO VP-RESULT                           00013320
               ELSE                                                     00013330
                   MOVE WS-RATE TO VP-RATE                              00013340
               END-IF END-IF END-IF                                     00013350
             WHEN 094                                                   00013360
               MOVE 223 TO WS-MIN                                       00013370
               MOVE 39412 TO WS-MAX                                     00013380
               MOVE 0.0331 TO WS-RATE                                   00013390
               IF VP-STATE NOT = 'A'                                    00013400
                   MOVE 'VP0002' TO VP-RESULT                           00013410
               ELSE IF VP-CHANNEL NOT = 'D'                             00013420
                   MOVE 'VP0003' TO VP-RESULT                           00013430
               ELSE IF VP-AMOUNT < WS-MIN                               00013440
                    OR VP-AMOUNT > WS-MAX                               00013450
                   MOVE 'VP0004' TO VP-RESULT                           00013460
               ELSE                                                     00013470
                   MOVE WS-RATE TO VP-RATE                              00013480
               END-IF END-IF END-IF                                     00013490
             WHEN 095                                                   00013500
               MOVE 230 TO WS-MIN                                       00013510
               MOVE 39456 TO WS-MAX                                     00013520
               MOVE 0.0342 TO WS-RATE                                   00013530
               IF VP-STATE NOT = 'A'                                    00013540
                   MOVE 'VP0002' TO VP-RESULT                           00013550
               ELSE IF VP-CHANNEL NOT = 'S'                             00013560
                   MOVE 'VP0003' TO VP-RESULT                           00013570
               ELSE IF VP-AMOUNT < WS-MIN                               00013580
                    OR VP-AMOUNT > WS-MAX                               00013590
                   MOVE 'VP0004' TO VP-RESULT                           00013600
               ELSE                                                     00013610
                   MOVE WS-RATE TO VP-RATE                              00013620
               END-IF END-IF END-IF                                     00013630
             WHEN 096                                                   00013640
               MOVE 237 TO WS-MIN                                       00013650
               MOVE 39500 TO WS-MAX                                     00013660
               MOVE 0.0353 TO WS-RATE                                   00013670
               IF VP-STATE NOT = 'A'                                    00013680
                   MOVE 'VP0002' TO VP-RESULT                           00013690
               ELSE IF VP-CHANNEL NOT = 'T'                             00013700
                   MOVE 'VP0003' TO VP-RESULT                           00013710
               ELSE IF VP-AMOUNT < WS-MIN                               00013720
                    OR VP-AMOUNT > WS-MAX                               00013730
                   MOVE 'VP0004' TO VP-RESULT                           00013740
               ELSE                                                     00013750
                   MOVE WS-RATE TO VP-RATE                              00013760
               END-IF END-IF END-IF                                     00013770
             WHEN 097                                                   00013780
               MOVE 244 TO WS-MIN                                       00013790
               MOVE 39544 TO WS-MAX                                     00013800
               MOVE 0.0364 TO WS-RATE                                   00013810
               IF VP-STATE NOT = 'A'                                    00013820
                   MOVE 'VP0002' TO VP-RESULT                           00013830
               ELSE IF VP-CHANNEL NOT = 'D'                             00013840
                   MOVE 'VP0003' TO VP-RESULT                           00013850
               ELSE IF VP-AMOUNT < WS-MIN                               00013860
                    OR VP-AMOUNT > WS-MAX                               00013870
                   MOVE 'VP0004' TO VP-RESULT                           00013880
               ELSE                                                     00013890
                   MOVE WS-RATE TO VP-RATE                              00013900
               END-IF END-IF END-IF                                     00013910
             WHEN 098                                                   00013920
               MOVE 251 TO WS-MIN                                       00013930
               MOVE 39588 TO WS-MAX                                     00013940
               MOVE 0.0375 TO WS-RATE                                   00013950
               IF VP-STATE NOT = 'A'                                    00013960
                   MOVE 'VP0002' TO VP-RESULT                           00013970
               ELSE IF VP-CHANNEL NOT = 'S'                             00013980
                   MOVE 'VP0003' TO VP-RESULT                           00013990
               ELSE IF VP-AMOUNT < WS-MIN                               00014000
                    OR VP-AMOUNT > WS-MAX                               00014010
                   MOVE 'VP0004' TO VP-RESULT                           00014020
               ELSE                                                     00014030
                   MOVE WS-RATE TO VP-RATE                              00014040
               END-IF END-IF END-IF                                     00014050
             WHEN 099                                                   00014060
               MOVE 258 TO WS-MIN                                       00014070
               MOVE 39632 TO WS-MAX                                     00014080
               MOVE 0.0386 TO WS-RATE                                   00014090
               IF VP-STATE NOT = 'A'                                    00014100
                   MOVE 'VP0002' TO VP-RESULT                           00014110
               ELSE IF VP-CHANNEL NOT = 'T'                             00014120
                   MOVE 'VP0003' TO VP-RESULT                           00014130
               ELSE IF VP-AMOUNT < WS-MIN                               00014140
                    OR VP-AMOUNT > WS-MAX                               00014150
                   MOVE 'VP0004' TO VP-RESULT                           00014160
               ELSE                                                     00014170
                   MOVE WS-RATE TO VP-RATE                              00014180
               END-IF END-IF END-IF                                     00014190
             WHEN 100                                                   00014200
               MOVE 265 TO WS-MIN                                       00014210
               MOVE 39676 TO WS-MAX                                     00014220
               MOVE 0.0397 TO WS-RATE                                   00014230
               IF VP-STATE NOT = 'A'                                    00014240
                   MOVE 'VP0002' TO VP-RESULT                           00014250
               ELSE IF VP-CHANNEL NOT = 'D'                             00014260
                   MOVE 'VP0003' TO VP-RESULT                           00014270
               ELSE IF VP-AMOUNT < WS-MIN                               00014280
                    OR VP-AMOUNT > WS-MAX                               00014290
                   MOVE 'VP0004' TO VP-RESULT                           00014300
               ELSE                                                     00014310
                   MOVE WS-RATE TO VP-RATE                              00014320
               END-IF END-IF END-IF                                     00014330
             WHEN 101                                                   00014340
               MOVE 272 TO WS-MIN                                       00014350
               MOVE 39720 TO WS-MAX                                     00014360
               MOVE 0.0408 TO WS-RATE                                   00014370
               IF VP-STATE NOT = 'A'                                    00014380
                   MOVE 'VP0002' TO VP-RESULT                           00014390
               ELSE IF VP-CHANNEL NOT = 'S'                             00014400
                   MOVE 'VP0003' TO VP-RESULT                           00014410
               ELSE IF VP-AMOUNT < WS-MIN                               00014420
                    OR VP-AMOUNT > WS-MAX                               00014430
                   MOVE 'VP0004' TO VP-RESULT                           00014440
               ELSE                                                     00014450
                   MOVE WS-RATE TO VP-RATE                              00014460
               END-IF END-IF END-IF                                     00014470
             WHEN 102                                                   00014480
               MOVE 279 TO WS-MIN                                       00014490
               MOVE 39764 TO WS-MAX                                     00014500
               MOVE 0.0419 TO WS-RATE                                   00014510
               IF VP-STATE NOT = 'A'                                    00014520
                   MOVE 'VP0002' TO VP-RESULT                           00014530
               ELSE IF VP-CHANNEL NOT = 'T'                             00014540
                   MOVE 'VP0003' TO VP-RESULT                           00014550
               ELSE IF VP-AMOUNT < WS-MIN                               00014560
                    OR VP-AMOUNT > WS-MAX                               00014570
                   MOVE 'VP0004' TO VP-RESULT                           00014580
               ELSE                                                     00014590
                   MOVE WS-RATE TO VP-RATE                              00014600
               END-IF END-IF END-IF                                     00014610
             WHEN 103                                                   00014620
               MOVE 286 TO WS-MIN                                       00014630
               MOVE 39808 TO WS-MAX                                     00014640
               MOVE 0.0430 TO WS-RATE                                   00014650
               IF VP-STATE NOT = 'A'                                    00014660
                   MOVE 'VP0002' TO VP-RESULT                           00014670
               ELSE IF VP-CHANNEL NOT = 'D'                             00014680
                   MOVE 'VP0003' TO VP-RESULT                           00014690
               ELSE IF VP-AMOUNT < WS-MIN                               00014700
                    OR VP-AMOUNT > WS-MAX                               00014710
                   MOVE 'VP0004' TO VP-RESULT                           00014720
               ELSE                                                     00014730
                   MOVE WS-RATE TO VP-RATE                              00014740
               END-IF END-IF END-IF                                     00014750
             WHEN 104                                                   00014760
               MOVE 293 TO WS-MIN                                       00014770
               MOVE 39852 TO WS-MAX                                     00014780
               MOVE 0.0441 TO WS-RATE                                   00014790
               IF VP-STATE NOT = 'A'                                    00014800
                   MOVE 'VP0002' TO VP-RESULT                           00014810
               ELSE IF VP-CHANNEL NOT = 'S'                             00014820
                   MOVE 'VP0003' TO VP-RESULT                           00014830
               ELSE IF VP-AMOUNT < WS-MIN                               00014840
                    OR VP-AMOUNT > WS-MAX                               00014850
                   MOVE 'VP0004' TO VP-RESULT                           00014860
               ELSE                                                     00014870
                   MOVE WS-RATE TO VP-RATE                              00014880
               END-IF END-IF END-IF                                     00014890
             WHEN 105                                                   00014900
               MOVE 300 TO WS-MIN                                       00014910
               MOVE 39896 TO WS-MAX                                     00014920
               MOVE 0.0452 TO WS-RATE                                   00014930
               IF VP-STATE NOT = 'A'                                    00014940
                   MOVE 'VP0002' TO VP-RESULT                           00014950
               ELSE IF VP-CHANNEL NOT = 'T'                             00014960
                   MOVE 'VP0003' TO VP-RESULT                           00014970
               ELSE IF VP-AMOUNT < WS-MIN                               00014980
                    OR VP-AMOUNT > WS-MAX                               00014990
                   MOVE 'VP0004' TO VP-RESULT                           00015000
               ELSE                                                     00015010
                   MOVE WS-RATE TO VP-RATE                              00015020
               END-IF END-IF END-IF                                     00015030
             WHEN OTHER                                                 00015040
               MOVE 'VP0006' TO VP-RESULT                               00015050
           END-EVALUATE.                                                00015060
