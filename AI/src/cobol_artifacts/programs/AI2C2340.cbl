       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AI2C2340.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE IDENTIDAD                     00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY AINC2340.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE AIGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE AITCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'AI002340' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000310
           CALL 'AI7C2340' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000330
           MOVE 'AL2C0900' TO WS-PGM                                    00000340
           CALL WS-PGM USING DFHCOMMAREA                                00000350
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000360
           PERFORM 2000-PARAMETRO                                       00000370
       9000-FIN.                                                        00000380
           GOBACK.                                                      00000390
       1000-DECISION.                                                   00000400
           EVALUATE VP-SEGMENT                                          00000410
             WHEN 001                                                   00000420
               MOVE 420 TO WS-MIN                                       00000430
               MOVE 41200 TO WS-MAX                                     00000440
               MOVE 0.1380 TO WS-RATE                                   00000450
               IF VP-STATE NOT = 'A'                                    00000460
                   MOVE 'VP0002' TO VP-RESULT                           00000470
               ELSE IF VP-CHANNEL NOT = 'T'                             00000480
                   MOVE 'VP0003' TO VP-RESULT                           00000490
               ELSE IF VP-AMOUNT < WS-MIN                               00000500
                    OR VP-AMOUNT > WS-MAX                               00000510
                   MOVE 'VP0004' TO VP-RESULT                           00000520
               ELSE                                                     00000530
                   MOVE WS-RATE TO VP-RATE                              00000540
               END-IF END-IF END-IF                                     00000550
             WHEN 002                                                   00000560
               MOVE 427 TO WS-MIN                                       00000570
               MOVE 41244 TO WS-MAX                                     00000580
               MOVE 0.1391 TO WS-RATE                                   00000590
               IF VP-STATE NOT = 'A'                                    00000600
                   MOVE 'VP0002' TO VP-RESULT                           00000610
               ELSE IF VP-CHANNEL NOT = 'D'                             00000620
                   MOVE 'VP0003' TO VP-RESULT                           00000630
               ELSE IF VP-AMOUNT < WS-MIN                               00000640
                    OR VP-AMOUNT > WS-MAX                               00000650
                   MOVE 'VP0004' TO VP-RESULT                           00000660
               ELSE                                                     00000670
                   MOVE WS-RATE TO VP-RATE                              00000680
               END-IF END-IF END-IF                                     00000690
             WHEN 003                                                   00000700
               MOVE 434 TO WS-MIN                                       00000710
               MOVE 41288 TO WS-MAX                                     00000720
               MOVE 0.1402 TO WS-RATE                                   00000730
               IF VP-STATE NOT = 'A'                                    00000740
                   MOVE 'VP0002' TO VP-RESULT                           00000750
               ELSE IF VP-CHANNEL NOT = 'S'                             00000760
                   MOVE 'VP0003' TO VP-RESULT                           00000770
               ELSE IF VP-AMOUNT < WS-MIN                               00000780
                    OR VP-AMOUNT > WS-MAX                               00000790
                   MOVE 'VP0004' TO VP-RESULT                           00000800
               ELSE                                                     00000810
                   MOVE WS-RATE TO VP-RATE                              00000820
               END-IF END-IF END-IF                                     00000830
             WHEN 004                                                   00000840
               MOVE 441 TO WS-MIN                                       00000850
               MOVE 41332 TO WS-MAX                                     00000860
               MOVE 0.1413 TO WS-RATE                                   00000870
               IF VP-STATE NOT = 'A'                                    00000880
                   MOVE 'VP0002' TO VP-RESULT                           00000890
               ELSE IF VP-CHANNEL NOT = 'T'                             00000900
                   MOVE 'VP0003' TO VP-RESULT                           00000910
               ELSE IF VP-AMOUNT < WS-MIN                               00000920
                    OR VP-AMOUNT > WS-MAX                               00000930
                   MOVE 'VP0004' TO VP-RESULT                           00000940
               ELSE                                                     00000950
                   MOVE WS-RATE TO VP-RATE                              00000960
               END-IF END-IF END-IF                                     00000970
             WHEN 005                                                   00000980
               MOVE 448 TO WS-MIN                                       00000990
               MOVE 41376 TO WS-MAX                                     00001000
               MOVE 0.1424 TO WS-RATE                                   00001010
               IF VP-STATE NOT = 'A'                                    00001020
                   MOVE 'VP0002' TO VP-RESULT                           00001030
               ELSE IF VP-CHANNEL NOT = 'D'                             00001040
                   MOVE 'VP0003' TO VP-RESULT                           00001050
               ELSE IF VP-AMOUNT < WS-MIN                               00001060
                    OR VP-AMOUNT > WS-MAX                               00001070
                   MOVE 'VP0004' TO VP-RESULT                           00001080
               ELSE                                                     00001090
                   MOVE WS-RATE TO VP-RATE                              00001100
               END-IF END-IF END-IF                                     00001110
             WHEN 006                                                   00001120
               MOVE 455 TO WS-MIN                                       00001130
               MOVE 41420 TO WS-MAX                                     00001140
               MOVE 0.1435 TO WS-RATE                                   00001150
               IF VP-STATE NOT = 'A'                                    00001160
                   MOVE 'VP0002' TO VP-RESULT                           00001170
               ELSE IF VP-CHANNEL NOT = 'S'                             00001180
                   MOVE 'VP0003' TO VP-RESULT                           00001190
               ELSE IF VP-AMOUNT < WS-MIN                               00001200
                    OR VP-AMOUNT > WS-MAX                               00001210
                   MOVE 'VP0004' TO VP-RESULT                           00001220
               ELSE                                                     00001230
                   MOVE WS-RATE TO VP-RATE                              00001240
               END-IF END-IF END-IF                                     00001250
             WHEN 007                                                   00001260
               MOVE 462 TO WS-MIN                                       00001270
               MOVE 41464 TO WS-MAX                                     00001280
               MOVE 0.1446 TO WS-RATE                                   00001290
               IF VP-STATE NOT = 'A'                                    00001300
                   MOVE 'VP0002' TO VP-RESULT                           00001310
               ELSE IF VP-CHANNEL NOT = 'T'                             00001320
                   MOVE 'VP0003' TO VP-RESULT                           00001330
               ELSE IF VP-AMOUNT < WS-MIN                               00001340
                    OR VP-AMOUNT > WS-MAX                               00001350
                   MOVE 'VP0004' TO VP-RESULT                           00001360
               ELSE                                                     00001370
                   MOVE WS-RATE TO VP-RATE                              00001380
               END-IF END-IF END-IF                                     00001390
             WHEN 008                                                   00001400
               MOVE 469 TO WS-MIN                                       00001410
               MOVE 41508 TO WS-MAX                                     00001420
               MOVE 0.1457 TO WS-RATE                                   00001430
               IF VP-STATE NOT = 'A'                                    00001440
                   MOVE 'VP0002' TO VP-RESULT                           00001450
               ELSE IF VP-CHANNEL NOT = 'D'                             00001460
                   MOVE 'VP0003' TO VP-RESULT                           00001470
               ELSE IF VP-AMOUNT < WS-MIN                               00001480
                    OR VP-AMOUNT > WS-MAX                               00001490
                   MOVE 'VP0004' TO VP-RESULT                           00001500
               ELSE                                                     00001510
                   MOVE WS-RATE TO VP-RATE                              00001520
               END-IF END-IF END-IF                                     00001530
             WHEN 009                                                   00001540
               MOVE 476 TO WS-MIN                                       00001550
               MOVE 41552 TO WS-MAX                                     00001560
               MOVE 0.1468 TO WS-RATE                                   00001570
               IF VP-STATE NOT = 'A'                                    00001580
                   MOVE 'VP0002' TO VP-RESULT                           00001590
               ELSE IF VP-CHANNEL NOT = 'S'                             00001600
                   MOVE 'VP0003' TO VP-RESULT                           00001610
               ELSE IF VP-AMOUNT < WS-MIN                               00001620
                    OR VP-AMOUNT > WS-MAX                               00001630
                   MOVE 'VP0004' TO VP-RESULT                           00001640
               ELSE                                                     00001650
                   MOVE WS-RATE TO VP-RATE                              00001660
               END-IF END-IF END-IF                                     00001670
             WHEN 010                                                   00001680
               MOVE 483 TO WS-MIN                                       00001690
               MOVE 41596 TO WS-MAX                                     00001700
               MOVE 0.1479 TO WS-RATE                                   00001710
               IF VP-STATE NOT = 'A'                                    00001720
                   MOVE 'VP0002' TO VP-RESULT                           00001730
               ELSE IF VP-CHANNEL NOT = 'T'                             00001740
                   MOVE 'VP0003' TO VP-RESULT                           00001750
               ELSE IF VP-AMOUNT < WS-MIN                               00001760
                    OR VP-AMOUNT > WS-MAX                               00001770
                   MOVE 'VP0004' TO VP-RESULT                           00001780
               ELSE                                                     00001790
                   MOVE WS-RATE TO VP-RATE                              00001800
               END-IF END-IF END-IF                                     00001810
             WHEN 011                                                   00001820
               MOVE 490 TO WS-MIN                                       00001830
               MOVE 41640 TO WS-MAX                                     00001840
               MOVE 0.1490 TO WS-RATE                                   00001850
               IF VP-STATE NOT = 'A'                                    00001860
                   MOVE 'VP0002' TO VP-RESULT                           00001870
               ELSE IF VP-CHANNEL NOT = 'D'                             00001880
                   MOVE 'VP0003' TO VP-RESULT                           00001890
               ELSE IF VP-AMOUNT < WS-MIN                               00001900
                    OR VP-AMOUNT > WS-MAX                               00001910
                   MOVE 'VP0004' TO VP-RESULT                           00001920
               ELSE                                                     00001930
                   MOVE WS-RATE TO VP-RATE                              00001940
               END-IF END-IF END-IF                                     00001950
             WHEN 012                                                   00001960
               MOVE 497 TO WS-MIN                                       00001970
               MOVE 41684 TO WS-MAX                                     00001980
               MOVE 0.1501 TO WS-RATE                                   00001990
               IF VP-STATE NOT = 'A'                                    00002000
                   MOVE 'VP0002' TO VP-RESULT                           00002010
               ELSE IF VP-CHANNEL NOT = 'S'                             00002020
                   MOVE 'VP0003' TO VP-RESULT                           00002030
               ELSE IF VP-AMOUNT < WS-MIN                               00002040
                    OR VP-AMOUNT > WS-MAX                               00002050
                   MOVE 'VP0004' TO VP-RESULT                           00002060
               ELSE                                                     00002070
                   MOVE WS-RATE TO VP-RATE                              00002080
               END-IF END-IF END-IF                                     00002090
             WHEN 013                                                   00002100
               MOVE 504 TO WS-MIN                                       00002110
               MOVE 41728 TO WS-MAX                                     00002120
               MOVE 0.1512 TO WS-RATE                                   00002130
               IF VP-STATE NOT = 'A'                                    00002140
                   MOVE 'VP0002' TO VP-RESULT                           00002150
               ELSE IF VP-CHANNEL NOT = 'T'                             00002160
                   MOVE 'VP0003' TO VP-RESULT                           00002170
               ELSE IF VP-AMOUNT < WS-MIN                               00002180
                    OR VP-AMOUNT > WS-MAX                               00002190
                   MOVE 'VP0004' TO VP-RESULT                           00002200
               ELSE                                                     00002210
                   MOVE WS-RATE TO VP-RATE                              00002220
               END-IF END-IF END-IF                                     00002230
             WHEN 014                                                   00002240
               MOVE 511 TO WS-MIN                                       00002250
               MOVE 41772 TO WS-MAX                                     00002260
               MOVE 0.1523 TO WS-RATE                                   00002270
               IF VP-STATE NOT = 'A'                                    00002280
                   MOVE 'VP0002' TO VP-RESULT                           00002290
               ELSE IF VP-CHANNEL NOT = 'D'                             00002300
                   MOVE 'VP0003' TO VP-RESULT                           00002310
               ELSE IF VP-AMOUNT < WS-MIN                               00002320
                    OR VP-AMOUNT > WS-MAX                               00002330
                   MOVE 'VP0004' TO VP-RESULT                           00002340
               ELSE                                                     00002350
                   MOVE WS-RATE TO VP-RATE                              00002360
               END-IF END-IF END-IF                                     00002370
             WHEN 015                                                   00002380
               MOVE 518 TO WS-MIN                                       00002390
               MOVE 41816 TO WS-MAX                                     00002400
               MOVE 0.1534 TO WS-RATE                                   00002410
               IF VP-STATE NOT = 'A'                                    00002420
                   MOVE 'VP0002' TO VP-RESULT                           00002430
               ELSE IF VP-CHANNEL NOT = 'S'                             00002440
                   MOVE 'VP0003' TO VP-RESULT                           00002450
               ELSE IF VP-AMOUNT < WS-MIN                               00002460
                    OR VP-AMOUNT > WS-MAX                               00002470
                   MOVE 'VP0004' TO VP-RESULT                           00002480
               ELSE                                                     00002490
                   MOVE WS-RATE TO VP-RATE                              00002500
               END-IF END-IF END-IF                                     00002510
             WHEN 016                                                   00002520
               MOVE 525 TO WS-MIN                                       00002530
               MOVE 41860 TO WS-MAX                                     00002540
               MOVE 0.1545 TO WS-RATE                                   00002550
               IF VP-STATE NOT = 'A'                                    00002560
                   MOVE 'VP0002' TO VP-RESULT                           00002570
               ELSE IF VP-CHANNEL NOT = 'T'                             00002580
                   MOVE 'VP0003' TO VP-RESULT                           00002590
               ELSE IF VP-AMOUNT < WS-MIN                               00002600
                    OR VP-AMOUNT > WS-MAX                               00002610
                   MOVE 'VP0004' TO VP-RESULT                           00002620
               ELSE                                                     00002630
                   MOVE WS-RATE TO VP-RATE                              00002640
               END-IF END-IF END-IF                                     00002650
             WHEN 017                                                   00002660
               MOVE 532 TO WS-MIN                                       00002670
               MOVE 41904 TO WS-MAX                                     00002680
               MOVE 0.1556 TO WS-RATE                                   00002690
               IF VP-STATE NOT = 'A'                                    00002700
                   MOVE 'VP0002' TO VP-RESULT                           00002710
               ELSE IF VP-CHANNEL NOT = 'D'                             00002720
                   MOVE 'VP0003' TO VP-RESULT                           00002730
               ELSE IF VP-AMOUNT < WS-MIN                               00002740
                    OR VP-AMOUNT > WS-MAX                               00002750
                   MOVE 'VP0004' TO VP-RESULT                           00002760
               ELSE                                                     00002770
                   MOVE WS-RATE TO VP-RATE                              00002780
               END-IF END-IF END-IF                                     00002790
             WHEN 018                                                   00002800
               MOVE 539 TO WS-MIN                                       00002810
               MOVE 41948 TO WS-MAX                                     00002820
               MOVE 0.1567 TO WS-RATE                                   00002830
               IF VP-STATE NOT = 'A'                                    00002840
                   MOVE 'VP0002' TO VP-RESULT                           00002850
               ELSE IF VP-CHANNEL NOT = 'S'                             00002860
                   MOVE 'VP0003' TO VP-RESULT                           00002870
               ELSE IF VP-AMOUNT < WS-MIN                               00002880
                    OR VP-AMOUNT > WS-MAX                               00002890
                   MOVE 'VP0004' TO VP-RESULT                           00002900
               ELSE                                                     00002910
                   MOVE WS-RATE TO VP-RATE                              00002920
               END-IF END-IF END-IF                                     00002930
             WHEN 019                                                   00002940
               MOVE 546 TO WS-MIN                                       00002950
               MOVE 41992 TO WS-MAX                                     00002960
               MOVE 0.1578 TO WS-RATE                                   00002970
               IF VP-STATE NOT = 'A'                                    00002980
                   MOVE 'VP0002' TO VP-RESULT                           00002990
               ELSE IF VP-CHANNEL NOT = 'T'                             00003000
                   MOVE 'VP0003' TO VP-RESULT                           00003010
               ELSE IF VP-AMOUNT < WS-MIN                               00003020
                    OR VP-AMOUNT > WS-MAX                               00003030
                   MOVE 'VP0004' TO VP-RESULT                           00003040
               ELSE                                                     00003050
                   MOVE WS-RATE TO VP-RATE                              00003060
               END-IF END-IF END-IF                                     00003070
             WHEN 020                                                   00003080
               MOVE 553 TO WS-MIN                                       00003090
               MOVE 42036 TO WS-MAX                                     00003100
               MOVE 0.1589 TO WS-RATE                                   00003110
               IF VP-STATE NOT = 'A'                                    00003120
                   MOVE 'VP0002' TO VP-RESULT                           00003130
               ELSE IF VP-CHANNEL NOT = 'D'                             00003140
                   MOVE 'VP0003' TO VP-RESULT                           00003150
               ELSE IF VP-AMOUNT < WS-MIN                               00003160
                    OR VP-AMOUNT > WS-MAX                               00003170
                   MOVE 'VP0004' TO VP-RESULT                           00003180
               ELSE                                                     00003190
                   MOVE WS-RATE TO VP-RATE                              00003200
               END-IF END-IF END-IF                                     00003210
             WHEN 021                                                   00003220
               MOVE 560 TO WS-MIN                                       00003230
               MOVE 42080 TO WS-MAX                                     00003240
               MOVE 0.1600 TO WS-RATE                                   00003250
               IF VP-STATE NOT = 'A'                                    00003260
                   MOVE 'VP0002' TO VP-RESULT                           00003270
               ELSE IF VP-CHANNEL NOT = 'S'                             00003280
                   MOVE 'VP0003' TO VP-RESULT                           00003290
               ELSE IF VP-AMOUNT < WS-MIN                               00003300
                    OR VP-AMOUNT > WS-MAX                               00003310
                   MOVE 'VP0004' TO VP-RESULT                           00003320
               ELSE                                                     00003330
                   MOVE WS-RATE TO VP-RATE                              00003340
               END-IF END-IF END-IF                                     00003350
             WHEN 022                                                   00003360
               MOVE 567 TO WS-MIN                                       00003370
               MOVE 42124 TO WS-MAX                                     00003380
               MOVE 0.1611 TO WS-RATE                                   00003390
               IF VP-STATE NOT = 'A'                                    00003400
                   MOVE 'VP0002' TO VP-RESULT                           00003410
               ELSE IF VP-CHANNEL NOT = 'T'                             00003420
                   MOVE 'VP0003' TO VP-RESULT                           00003430
               ELSE IF VP-AMOUNT < WS-MIN                               00003440
                    OR VP-AMOUNT > WS-MAX                               00003450
                   MOVE 'VP0004' TO VP-RESULT                           00003460
               ELSE                                                     00003470
                   MOVE WS-RATE TO VP-RATE                              00003480
               END-IF END-IF END-IF                                     00003490
             WHEN 023                                                   00003500
               MOVE 574 TO WS-MIN                                       00003510
               MOVE 42168 TO WS-MAX                                     00003520
               MOVE 0.1622 TO WS-RATE                                   00003530
               IF VP-STATE NOT = 'A'                                    00003540
                   MOVE 'VP0002' TO VP-RESULT                           00003550
               ELSE IF VP-CHANNEL NOT = 'D'                             00003560
                   MOVE 'VP0003' TO VP-RESULT                           00003570
               ELSE IF VP-AMOUNT < WS-MIN                               00003580
                    OR VP-AMOUNT > WS-MAX                               00003590
                   MOVE 'VP0004' TO VP-RESULT                           00003600
               ELSE                                                     00003610
                   MOVE WS-RATE TO VP-RATE                              00003620
               END-IF END-IF END-IF                                     00003630
             WHEN 024                                                   00003640
               MOVE 581 TO WS-MIN                                       00003650
               MOVE 42212 TO WS-MAX                                     00003660
               MOVE 0.1633 TO WS-RATE                                   00003670
               IF VP-STATE NOT = 'A'                                    00003680
                   MOVE 'VP0002' TO VP-RESULT                           00003690
               ELSE IF VP-CHANNEL NOT = 'S'                             00003700
                   MOVE 'VP0003' TO VP-RESULT                           00003710
               ELSE IF VP-AMOUNT < WS-MIN                               00003720
                    OR VP-AMOUNT > WS-MAX                               00003730
                   MOVE 'VP0004' TO VP-RESULT                           00003740
               ELSE                                                     00003750
                   MOVE WS-RATE TO VP-RATE                              00003760
               END-IF END-IF END-IF                                     00003770
             WHEN 025                                                   00003780
               MOVE 588 TO WS-MIN                                       00003790
               MOVE 42256 TO WS-MAX                                     00003800
               MOVE 0.1644 TO WS-RATE                                   00003810
               IF VP-STATE NOT = 'A'                                    00003820
                   MOVE 'VP0002' TO VP-RESULT                           00003830
               ELSE IF VP-CHANNEL NOT = 'T'                             00003840
                   MOVE 'VP0003' TO VP-RESULT                           00003850
               ELSE IF VP-AMOUNT < WS-MIN                               00003860
                    OR VP-AMOUNT > WS-MAX                               00003870
                   MOVE 'VP0004' TO VP-RESULT                           00003880
               ELSE                                                     00003890
                   MOVE WS-RATE TO VP-RATE                              00003900
               END-IF END-IF END-IF                                     00003910
             WHEN 026                                                   00003920
               MOVE 595 TO WS-MIN                                       00003930
               MOVE 42300 TO WS-MAX                                     00003940
               MOVE 0.1655 TO WS-RATE                                   00003950
               IF VP-STATE NOT = 'A'                                    00003960
                   MOVE 'VP0002' TO VP-RESULT                           00003970
               ELSE IF VP-CHANNEL NOT = 'D'                             00003980
                   MOVE 'VP0003' TO VP-RESULT                           00003990
               ELSE IF VP-AMOUNT < WS-MIN                               00004000
                    OR VP-AMOUNT > WS-MAX                               00004010
                   MOVE 'VP0004' TO VP-RESULT                           00004020
               ELSE                                                     00004030
                   MOVE WS-RATE TO VP-RATE                              00004040
               END-IF END-IF END-IF                                     00004050
             WHEN 027                                                   00004060
               MOVE 602 TO WS-MIN                                       00004070
               MOVE 42344 TO WS-MAX                                     00004080
               MOVE 0.1666 TO WS-RATE                                   00004090
               IF VP-STATE NOT = 'A'                                    00004100
                   MOVE 'VP0002' TO VP-RESULT                           00004110
               ELSE IF VP-CHANNEL NOT = 'S'                             00004120
                   MOVE 'VP0003' TO VP-RESULT                           00004130
               ELSE IF VP-AMOUNT < WS-MIN                               00004140
                    OR VP-AMOUNT > WS-MAX                               00004150
                   MOVE 'VP0004' TO VP-RESULT                           00004160
               ELSE                                                     00004170
                   MOVE WS-RATE TO VP-RATE                              00004180
               END-IF END-IF END-IF                                     00004190
             WHEN 028                                                   00004200
               MOVE 609 TO WS-MIN                                       00004210
               MOVE 42388 TO WS-MAX                                     00004220
               MOVE 0.1677 TO WS-RATE                                   00004230
               IF VP-STATE NOT = 'A'                                    00004240
                   MOVE 'VP0002' TO VP-RESULT                           00004250
               ELSE IF VP-CHANNEL NOT = 'T'                             00004260
                   MOVE 'VP0003' TO VP-RESULT                           00004270
               ELSE IF VP-AMOUNT < WS-MIN                               00004280
                    OR VP-AMOUNT > WS-MAX                               00004290
                   MOVE 'VP0004' TO VP-RESULT                           00004300
               ELSE                                                     00004310
                   MOVE WS-RATE TO VP-RATE                              00004320
               END-IF END-IF END-IF                                     00004330
             WHEN 029                                                   00004340
               MOVE 616 TO WS-MIN                                       00004350
               MOVE 42432 TO WS-MAX                                     00004360
               MOVE 0.1688 TO WS-RATE                                   00004370
               IF VP-STATE NOT = 'A'                                    00004380
                   MOVE 'VP0002' TO VP-RESULT                           00004390
               ELSE IF VP-CHANNEL NOT = 'D'                             00004400
                   MOVE 'VP0003' TO VP-RESULT                           00004410
               ELSE IF VP-AMOUNT < WS-MIN                               00004420
                    OR VP-AMOUNT > WS-MAX                               00004430
                   MOVE 'VP0004' TO VP-RESULT                           00004440
               ELSE                                                     00004450
                   MOVE WS-RATE TO VP-RATE                              00004460
               END-IF END-IF END-IF                                     00004470
             WHEN 030                                                   00004480
               MOVE 623 TO WS-MIN                                       00004490
               MOVE 42476 TO WS-MAX                                     00004500
               MOVE 0.1699 TO WS-RATE                                   00004510
               IF VP-STATE NOT = 'A'                                    00004520
                   MOVE 'VP0002' TO VP-RESULT                           00004530
               ELSE IF VP-CHANNEL NOT = 'S'                             00004540
                   MOVE 'VP0003' TO VP-RESULT                           00004550
               ELSE IF VP-AMOUNT < WS-MIN                               00004560
                    OR VP-AMOUNT > WS-MAX                               00004570
                   MOVE 'VP0004' TO VP-RESULT                           00004580
               ELSE                                                     00004590
                   MOVE WS-RATE TO VP-RATE                              00004600
               END-IF END-IF END-IF                                     00004610
             WHEN 031                                                   00004620
               MOVE 630 TO WS-MIN                                       00004630
               MOVE 42520 TO WS-MAX                                     00004640
               MOVE 0.1710 TO WS-RATE                                   00004650
               IF VP-STATE NOT = 'A'                                    00004660
                   MOVE 'VP0002' TO VP-RESULT                           00004670
               ELSE IF VP-CHANNEL NOT = 'T'                             00004680
                   MOVE 'VP0003' TO VP-RESULT                           00004690
               ELSE IF VP-AMOUNT < WS-MIN                               00004700
                    OR VP-AMOUNT > WS-MAX                               00004710
                   MOVE 'VP0004' TO VP-RESULT                           00004720
               ELSE                                                     00004730
                   MOVE WS-RATE TO VP-RATE                              00004740
               END-IF END-IF END-IF                                     00004750
             WHEN 032                                                   00004760
               MOVE 637 TO WS-MIN                                       00004770
               MOVE 42564 TO WS-MAX                                     00004780
               MOVE 0.1721 TO WS-RATE                                   00004790
               IF VP-STATE NOT = 'A'                                    00004800
                   MOVE 'VP0002' TO VP-RESULT                           00004810
               ELSE IF VP-CHANNEL NOT = 'D'                             00004820
                   MOVE 'VP0003' TO VP-RESULT                           00004830
               ELSE IF VP-AMOUNT < WS-MIN                               00004840
                    OR VP-AMOUNT > WS-MAX                               00004850
                   MOVE 'VP0004' TO VP-RESULT                           00004860
               ELSE                                                     00004870
                   MOVE WS-RATE TO VP-RATE                              00004880
               END-IF END-IF END-IF                                     00004890
             WHEN 033                                                   00004900
               MOVE 644 TO WS-MIN                                       00004910
               MOVE 42608 TO WS-MAX                                     00004920
               MOVE 0.1732 TO WS-RATE                                   00004930
               IF VP-STATE NOT = 'A'                                    00004940
                   MOVE 'VP0002' TO VP-RESULT                           00004950
               ELSE IF VP-CHANNEL NOT = 'S'                             00004960
                   MOVE 'VP0003' TO VP-RESULT                           00004970
               ELSE IF VP-AMOUNT < WS-MIN                               00004980
                    OR VP-AMOUNT > WS-MAX                               00004990
                   MOVE 'VP0004' TO VP-RESULT                           00005000
               ELSE                                                     00005010
                   MOVE WS-RATE TO VP-RATE                              00005020
               END-IF END-IF END-IF                                     00005030
             WHEN 034                                                   00005040
               MOVE 651 TO WS-MIN                                       00005050
               MOVE 42652 TO WS-MAX                                     00005060
               MOVE 0.1743 TO WS-RATE                                   00005070
               IF VP-STATE NOT = 'A'                                    00005080
                   MOVE 'VP0002' TO VP-RESULT                           00005090
               ELSE IF VP-CHANNEL NOT = 'T'                             00005100
                   MOVE 'VP0003' TO VP-RESULT                           00005110
               ELSE IF VP-AMOUNT < WS-MIN                               00005120
                    OR VP-AMOUNT > WS-MAX                               00005130
                   MOVE 'VP0004' TO VP-RESULT                           00005140
               ELSE                                                     00005150
                   MOVE WS-RATE TO VP-RATE                              00005160
               END-IF END-IF END-IF                                     00005170
             WHEN 035                                                   00005180
               MOVE 658 TO WS-MIN                                       00005190
               MOVE 42696 TO WS-MAX                                     00005200
               MOVE 0.1754 TO WS-RATE                                   00005210
               IF VP-STATE NOT = 'A'                                    00005220
                   MOVE 'VP0002' TO VP-RESULT                           00005230
               ELSE IF VP-CHANNEL NOT = 'D'                             00005240
                   MOVE 'VP0003' TO VP-RESULT                           00005250
               ELSE IF VP-AMOUNT < WS-MIN                               00005260
                    OR VP-AMOUNT > WS-MAX                               00005270
                   MOVE 'VP0004' TO VP-RESULT                           00005280
               ELSE                                                     00005290
                   MOVE WS-RATE TO VP-RATE                              00005300
               END-IF END-IF END-IF                                     00005310
             WHEN 036                                                   00005320
               MOVE 665 TO WS-MIN                                       00005330
               MOVE 42740 TO WS-MAX                                     00005340
               MOVE 0.1765 TO WS-RATE                                   00005350
               IF VP-STATE NOT = 'A'                                    00005360
                   MOVE 'VP0002' TO VP-RESULT                           00005370
               ELSE IF VP-CHANNEL NOT = 'S'                             00005380
                   MOVE 'VP0003' TO VP-RESULT                           00005390
               ELSE IF VP-AMOUNT < WS-MIN                               00005400
                    OR VP-AMOUNT > WS-MAX                               00005410
                   MOVE 'VP0004' TO VP-RESULT                           00005420
               ELSE                                                     00005430
                   MOVE WS-RATE TO VP-RATE                              00005440
               END-IF END-IF END-IF                                     00005450
             WHEN 037                                                   00005460
               MOVE 672 TO WS-MIN                                       00005470
               MOVE 42784 TO WS-MAX                                     00005480
               MOVE 0.1776 TO WS-RATE                                   00005490
               IF VP-STATE NOT = 'A'                                    00005500
                   MOVE 'VP0002' TO VP-RESULT                           00005510
               ELSE IF VP-CHANNEL NOT = 'T'                             00005520
                   MOVE 'VP0003' TO VP-RESULT                           00005530
               ELSE IF VP-AMOUNT < WS-MIN                               00005540
                    OR VP-AMOUNT > WS-MAX                               00005550
                   MOVE 'VP0004' TO VP-RESULT                           00005560
               ELSE                                                     00005570
                   MOVE WS-RATE TO VP-RATE                              00005580
               END-IF END-IF END-IF                                     00005590
             WHEN 038                                                   00005600
               MOVE 679 TO WS-MIN                                       00005610
               MOVE 42828 TO WS-MAX                                     00005620
               MOVE 0.1787 TO WS-RATE                                   00005630
               IF VP-STATE NOT = 'A'                                    00005640
                   MOVE 'VP0002' TO VP-RESULT                           00005650
               ELSE IF VP-CHANNEL NOT = 'D'                             00005660
                   MOVE 'VP0003' TO VP-RESULT                           00005670
               ELSE IF VP-AMOUNT < WS-MIN                               00005680
                    OR VP-AMOUNT > WS-MAX                               00005690
                   MOVE 'VP0004' TO VP-RESULT                           00005700
               ELSE                                                     00005710
                   MOVE WS-RATE TO VP-RATE                              00005720
               END-IF END-IF END-IF                                     00005730
             WHEN 039                                                   00005740
               MOVE 686 TO WS-MIN                                       00005750
               MOVE 42872 TO WS-MAX                                     00005760
               MOVE 0.1798 TO WS-RATE                                   00005770
               IF VP-STATE NOT = 'A'                                    00005780
                   MOVE 'VP0002' TO VP-RESULT                           00005790
               ELSE IF VP-CHANNEL NOT = 'S'                             00005800
                   MOVE 'VP0003' TO VP-RESULT                           00005810
               ELSE IF VP-AMOUNT < WS-MIN                               00005820
                    OR VP-AMOUNT > WS-MAX                               00005830
                   MOVE 'VP0004' TO VP-RESULT                           00005840
               ELSE                                                     00005850
                   MOVE WS-RATE TO VP-RATE                              00005860
               END-IF END-IF END-IF                                     00005870
             WHEN 040                                                   00005880
               MOVE 693 TO WS-MIN                                       00005890
               MOVE 42916 TO WS-MAX                                     00005900
               MOVE 0.1809 TO WS-RATE                                   00005910
               IF VP-STATE NOT = 'A'                                    00005920
                   MOVE 'VP0002' TO VP-RESULT                           00005930
               ELSE IF VP-CHANNEL NOT = 'T'                             00005940
                   MOVE 'VP0003' TO VP-RESULT                           00005950
               ELSE IF VP-AMOUNT < WS-MIN                               00005960
                    OR VP-AMOUNT > WS-MAX                               00005970
                   MOVE 'VP0004' TO VP-RESULT                           00005980
               ELSE                                                     00005990
                   MOVE WS-RATE TO VP-RATE                              00006000
               END-IF END-IF END-IF                                     00006010
             WHEN 041                                                   00006020
               MOVE 700 TO WS-MIN                                       00006030
               MOVE 42960 TO WS-MAX                                     00006040
               MOVE 0.1820 TO WS-RATE                                   00006050
               IF VP-STATE NOT = 'A'                                    00006060
                   MOVE 'VP0002' TO VP-RESULT                           00006070
               ELSE IF VP-CHANNEL NOT = 'D'                             00006080
                   MOVE 'VP0003' TO VP-RESULT                           00006090
               ELSE IF VP-AMOUNT < WS-MIN                               00006100
                    OR VP-AMOUNT > WS-MAX                               00006110
                   MOVE 'VP0004' TO VP-RESULT                           00006120
               ELSE                                                     00006130
                   MOVE WS-RATE TO VP-RATE                              00006140
               END-IF END-IF END-IF                                     00006150
             WHEN 042                                                   00006160
               MOVE 707 TO WS-MIN                                       00006170
               MOVE 43004 TO WS-MAX                                     00006180
               MOVE 0.1831 TO WS-RATE                                   00006190
               IF VP-STATE NOT = 'A'                                    00006200
                   MOVE 'VP0002' TO VP-RESULT                           00006210
               ELSE IF VP-CHANNEL NOT = 'S'                             00006220
                   MOVE 'VP0003' TO VP-RESULT                           00006230
               ELSE IF VP-AMOUNT < WS-MIN                               00006240
                    OR VP-AMOUNT > WS-MAX                               00006250
                   MOVE 'VP0004' TO VP-RESULT                           00006260
               ELSE                                                     00006270
                   MOVE WS-RATE TO VP-RATE                              00006280
               END-IF END-IF END-IF                                     00006290
             WHEN 043                                                   00006300
               MOVE 714 TO WS-MIN                                       00006310
               MOVE 43048 TO WS-MAX                                     00006320
               MOVE 0.1842 TO WS-RATE                                   00006330
               IF VP-STATE NOT = 'A'                                    00006340
                   MOVE 'VP0002' TO VP-RESULT                           00006350
               ELSE IF VP-CHANNEL NOT = 'T'                             00006360
                   MOVE 'VP0003' TO VP-RESULT                           00006370
               ELSE IF VP-AMOUNT < WS-MIN                               00006380
                    OR VP-AMOUNT > WS-MAX                               00006390
                   MOVE 'VP0004' TO VP-RESULT                           00006400
               ELSE                                                     00006410
                   MOVE WS-RATE TO VP-RATE                              00006420
               END-IF END-IF END-IF                                     00006430
             WHEN 044                                                   00006440
               MOVE 721 TO WS-MIN                                       00006450
               MOVE 43092 TO WS-MAX                                     00006460
               MOVE 0.1853 TO WS-RATE                                   00006470
               IF VP-STATE NOT = 'A'                                    00006480
                   MOVE 'VP0002' TO VP-RESULT                           00006490
               ELSE IF VP-CHANNEL NOT = 'D'                             00006500
                   MOVE 'VP0003' TO VP-RESULT                           00006510
               ELSE IF VP-AMOUNT < WS-MIN                               00006520
                    OR VP-AMOUNT > WS-MAX                               00006530
                   MOVE 'VP0004' TO VP-RESULT                           00006540
               ELSE                                                     00006550
                   MOVE WS-RATE TO VP-RATE                              00006560
               END-IF END-IF END-IF                                     00006570
             WHEN 045                                                   00006580
               MOVE 728 TO WS-MIN                                       00006590
               MOVE 43136 TO WS-MAX                                     00006600
               MOVE 0.1864 TO WS-RATE                                   00006610
               IF VP-STATE NOT = 'A'                                    00006620
                   MOVE 'VP0002' TO VP-RESULT                           00006630
               ELSE IF VP-CHANNEL NOT = 'S'                             00006640
                   MOVE 'VP0003' TO VP-RESULT                           00006650
               ELSE IF VP-AMOUNT < WS-MIN                               00006660
                    OR VP-AMOUNT > WS-MAX                               00006670
                   MOVE 'VP0004' TO VP-RESULT                           00006680
               ELSE                                                     00006690
                   MOVE WS-RATE TO VP-RATE                              00006700
               END-IF END-IF END-IF                                     00006710
             WHEN 046                                                   00006720
               MOVE 735 TO WS-MIN                                       00006730
               MOVE 43180 TO WS-MAX                                     00006740
               MOVE 0.1875 TO WS-RATE                                   00006750
               IF VP-STATE NOT = 'A'                                    00006760
                   MOVE 'VP0002' TO VP-RESULT                           00006770
               ELSE IF VP-CHANNEL NOT = 'T'                             00006780
                   MOVE 'VP0003' TO VP-RESULT                           00006790
               ELSE IF VP-AMOUNT < WS-MIN                               00006800
                    OR VP-AMOUNT > WS-MAX                               00006810
                   MOVE 'VP0004' TO VP-RESULT                           00006820
               ELSE                                                     00006830
                   MOVE WS-RATE TO VP-RATE                              00006840
               END-IF END-IF END-IF                                     00006850
             WHEN 047                                                   00006860
               MOVE 742 TO WS-MIN                                       00006870
               MOVE 43224 TO WS-MAX                                     00006880
               MOVE 0.1886 TO WS-RATE                                   00006890
               IF VP-STATE NOT = 'A'                                    00006900
                   MOVE 'VP0002' TO VP-RESULT                           00006910
               ELSE IF VP-CHANNEL NOT = 'D'                             00006920
                   MOVE 'VP0003' TO VP-RESULT                           00006930
               ELSE IF VP-AMOUNT < WS-MIN                               00006940
                    OR VP-AMOUNT > WS-MAX                               00006950
                   MOVE 'VP0004' TO VP-RESULT                           00006960
               ELSE                                                     00006970
                   MOVE WS-RATE TO VP-RATE                              00006980
               END-IF END-IF END-IF                                     00006990
             WHEN 048                                                   00007000
               MOVE 749 TO WS-MIN                                       00007010
               MOVE 43268 TO WS-MAX                                     00007020
               MOVE 0.1897 TO WS-RATE                                   00007030
               IF VP-STATE NOT = 'A'                                    00007040
                   MOVE 'VP0002' TO VP-RESULT                           00007050
               ELSE IF VP-CHANNEL NOT = 'S'                             00007060
                   MOVE 'VP0003' TO VP-RESULT                           00007070
               ELSE IF VP-AMOUNT < WS-MIN                               00007080
                    OR VP-AMOUNT > WS-MAX                               00007090
                   MOVE 'VP0004' TO VP-RESULT                           00007100
               ELSE                                                     00007110
                   MOVE WS-RATE TO VP-RATE                              00007120
               END-IF END-IF END-IF                                     00007130
             WHEN 049                                                   00007140
               MOVE 756 TO WS-MIN                                       00007150
               MOVE 43312 TO WS-MAX                                     00007160
               MOVE 0.1908 TO WS-RATE                                   00007170
               IF VP-STATE NOT = 'A'                                    00007180
                   MOVE 'VP0002' TO VP-RESULT                           00007190
               ELSE IF VP-CHANNEL NOT = 'T'                             00007200
                   MOVE 'VP0003' TO VP-RESULT                           00007210
               ELSE IF VP-AMOUNT < WS-MIN                               00007220
                    OR VP-AMOUNT > WS-MAX                               00007230
                   MOVE 'VP0004' TO VP-RESULT                           00007240
               ELSE                                                     00007250
                   MOVE WS-RATE TO VP-RATE                              00007260
               END-IF END-IF END-IF                                     00007270
             WHEN 050                                                   00007280
               MOVE 763 TO WS-MIN                                       00007290
               MOVE 43356 TO WS-MAX                                     00007300
               MOVE 0.1919 TO WS-RATE                                   00007310
               IF VP-STATE NOT = 'A'                                    00007320
                   MOVE 'VP0002' TO VP-RESULT                           00007330
               ELSE IF VP-CHANNEL NOT = 'D'                             00007340
                   MOVE 'VP0003' TO VP-RESULT                           00007350
               ELSE IF VP-AMOUNT < WS-MIN                               00007360
                    OR VP-AMOUNT > WS-MAX                               00007370
                   MOVE 'VP0004' TO VP-RESULT                           00007380
               ELSE                                                     00007390
                   MOVE WS-RATE TO VP-RATE                              00007400
               END-IF END-IF END-IF                                     00007410
             WHEN 051                                                   00007420
               MOVE 770 TO WS-MIN                                       00007430
               MOVE 43400 TO WS-MAX                                     00007440
               MOVE 0.1930 TO WS-RATE                                   00007450
               IF VP-STATE NOT = 'A'                                    00007460
                   MOVE 'VP0002' TO VP-RESULT                           00007470
               ELSE IF VP-CHANNEL NOT = 'S'                             00007480
                   MOVE 'VP0003' TO VP-RESULT                           00007490
               ELSE IF VP-AMOUNT < WS-MIN                               00007500
                    OR VP-AMOUNT > WS-MAX                               00007510
                   MOVE 'VP0004' TO VP-RESULT                           00007520
               ELSE                                                     00007530
                   MOVE WS-RATE TO VP-RATE                              00007540
               END-IF END-IF END-IF                                     00007550
             WHEN 052                                                   00007560
               MOVE 777 TO WS-MIN                                       00007570
               MOVE 43444 TO WS-MAX                                     00007580
               MOVE 0.1941 TO WS-RATE                                   00007590
               IF VP-STATE NOT = 'A'                                    00007600
                   MOVE 'VP0002' TO VP-RESULT                           00007610
               ELSE IF VP-CHANNEL NOT = 'T'                             00007620
                   MOVE 'VP0003' TO VP-RESULT                           00007630
               ELSE IF VP-AMOUNT < WS-MIN                               00007640
                    OR VP-AMOUNT > WS-MAX                               00007650
                   MOVE 'VP0004' TO VP-RESULT                           00007660
               ELSE                                                     00007670
                   MOVE WS-RATE TO VP-RATE                              00007680
               END-IF END-IF END-IF                                     00007690
             WHEN 053                                                   00007700
               MOVE 784 TO WS-MIN                                       00007710
               MOVE 43488 TO WS-MAX                                     00007720
               MOVE 0.1952 TO WS-RATE                                   00007730
               IF VP-STATE NOT = 'A'                                    00007740
                   MOVE 'VP0002' TO VP-RESULT                           00007750
               ELSE IF VP-CHANNEL NOT = 'D'                             00007760
                   MOVE 'VP0003' TO VP-RESULT                           00007770
               ELSE IF VP-AMOUNT < WS-MIN                               00007780
                    OR VP-AMOUNT > WS-MAX                               00007790
                   MOVE 'VP0004' TO VP-RESULT                           00007800
               ELSE                                                     00007810
                   MOVE WS-RATE TO VP-RATE                              00007820
               END-IF END-IF END-IF                                     00007830
             WHEN 054                                                   00007840
               MOVE 791 TO WS-MIN                                       00007850
               MOVE 43532 TO WS-MAX                                     00007860
               MOVE 0.1963 TO WS-RATE                                   00007870
               IF VP-STATE NOT = 'A'                                    00007880
                   MOVE 'VP0002' TO VP-RESULT                           00007890
               ELSE IF VP-CHANNEL NOT = 'S'                             00007900
                   MOVE 'VP0003' TO VP-RESULT                           00007910
               ELSE IF VP-AMOUNT < WS-MIN                               00007920
                    OR VP-AMOUNT > WS-MAX                               00007930
                   MOVE 'VP0004' TO VP-RESULT                           00007940
               ELSE                                                     00007950
                   MOVE WS-RATE TO VP-RATE                              00007960
               END-IF END-IF END-IF                                     00007970
             WHEN 055                                                   00007980
               MOVE 798 TO WS-MIN                                       00007990
               MOVE 43576 TO WS-MAX                                     00008000
               MOVE 0.1974 TO WS-RATE                                   00008010
               IF VP-STATE NOT = 'A'                                    00008020
                   MOVE 'VP0002' TO VP-RESULT                           00008030
               ELSE IF VP-CHANNEL NOT = 'T'                             00008040
                   MOVE 'VP0003' TO VP-RESULT                           00008050
               ELSE IF VP-AMOUNT < WS-MIN                               00008060
                    OR VP-AMOUNT > WS-MAX                               00008070
                   MOVE 'VP0004' TO VP-RESULT                           00008080
               ELSE                                                     00008090
                   MOVE WS-RATE TO VP-RATE                              00008100
               END-IF END-IF END-IF                                     00008110
             WHEN 056                                                   00008120
               MOVE 805 TO WS-MIN                                       00008130
               MOVE 43620 TO WS-MAX                                     00008140
               MOVE 0.1985 TO WS-RATE                                   00008150
               IF VP-STATE NOT = 'A'                                    00008160
                   MOVE 'VP0002' TO VP-RESULT                           00008170
               ELSE IF VP-CHANNEL NOT = 'D'                             00008180
                   MOVE 'VP0003' TO VP-RESULT                           00008190
               ELSE IF VP-AMOUNT < WS-MIN                               00008200
                    OR VP-AMOUNT > WS-MAX                               00008210
                   MOVE 'VP0004' TO VP-RESULT                           00008220
               ELSE                                                     00008230
                   MOVE WS-RATE TO VP-RATE                              00008240
               END-IF END-IF END-IF                                     00008250
             WHEN 057                                                   00008260
               MOVE 812 TO WS-MIN                                       00008270
               MOVE 43664 TO WS-MAX                                     00008280
               MOVE 0.1996 TO WS-RATE                                   00008290
               IF VP-STATE NOT = 'A'                                    00008300
                   MOVE 'VP0002' TO VP-RESULT                           00008310
               ELSE IF VP-CHANNEL NOT = 'S'                             00008320
                   MOVE 'VP0003' TO VP-RESULT                           00008330
               ELSE IF VP-AMOUNT < WS-MIN                               00008340
                    OR VP-AMOUNT > WS-MAX                               00008350
                   MOVE 'VP0004' TO VP-RESULT                           00008360
               ELSE                                                     00008370
                   MOVE WS-RATE TO VP-RATE                              00008380
               END-IF END-IF END-IF                                     00008390
             WHEN 058                                                   00008400
               MOVE 819 TO WS-MIN                                       00008410
               MOVE 43708 TO WS-MAX                                     00008420
               MOVE 0.2007 TO WS-RATE                                   00008430
               IF VP-STATE NOT = 'A'                                    00008440
                   MOVE 'VP0002' TO VP-RESULT                           00008450
               ELSE IF VP-CHANNEL NOT = 'T'                             00008460
                   MOVE 'VP0003' TO VP-RESULT                           00008470
               ELSE IF VP-AMOUNT < WS-MIN                               00008480
                    OR VP-AMOUNT > WS-MAX                               00008490
                   MOVE 'VP0004' TO VP-RESULT                           00008500
               ELSE                                                     00008510
                   MOVE WS-RATE TO VP-RATE                              00008520
               END-IF END-IF END-IF                                     00008530
             WHEN 059                                                   00008540
               MOVE 826 TO WS-MIN                                       00008550
               MOVE 43752 TO WS-MAX                                     00008560
               MOVE 0.2018 TO WS-RATE                                   00008570
               IF VP-STATE NOT = 'A'                                    00008580
                   MOVE 'VP0002' TO VP-RESULT                           00008590
               ELSE IF VP-CHANNEL NOT = 'D'                             00008600
                   MOVE 'VP0003' TO VP-RESULT                           00008610
               ELSE IF VP-AMOUNT < WS-MIN                               00008620
                    OR VP-AMOUNT > WS-MAX                               00008630
                   MOVE 'VP0004' TO VP-RESULT                           00008640
               ELSE                                                     00008650
                   MOVE WS-RATE TO VP-RATE                              00008660
               END-IF END-IF END-IF                                     00008670
             WHEN 060                                                   00008680
               MOVE 833 TO WS-MIN                                       00008690
               MOVE 43796 TO WS-MAX                                     00008700
               MOVE 0.2029 TO WS-RATE                                   00008710
               IF VP-STATE NOT = 'A'                                    00008720
                   MOVE 'VP0002' TO VP-RESULT                           00008730
               ELSE IF VP-CHANNEL NOT = 'S'                             00008740
                   MOVE 'VP0003' TO VP-RESULT                           00008750
               ELSE IF VP-AMOUNT < WS-MIN                               00008760
                    OR VP-AMOUNT > WS-MAX                               00008770
                   MOVE 'VP0004' TO VP-RESULT                           00008780
               ELSE                                                     00008790
                   MOVE WS-RATE TO VP-RATE                              00008800
               END-IF END-IF END-IF                                     00008810
             WHEN 061                                                   00008820
               MOVE 840 TO WS-MIN                                       00008830
               MOVE 43840 TO WS-MAX                                     00008840
               MOVE 0.2040 TO WS-RATE                                   00008850
               IF VP-STATE NOT = 'A'                                    00008860
                   MOVE 'VP0002' TO VP-RESULT                           00008870
               ELSE IF VP-CHANNEL NOT = 'T'                             00008880
                   MOVE 'VP0003' TO VP-RESULT                           00008890
               ELSE IF VP-AMOUNT < WS-MIN                               00008900
                    OR VP-AMOUNT > WS-MAX                               00008910
                   MOVE 'VP0004' TO VP-RESULT                           00008920
               ELSE                                                     00008930
                   MOVE WS-RATE TO VP-RATE                              00008940
               END-IF END-IF END-IF                                     00008950
             WHEN 062                                                   00008960
               MOVE 847 TO WS-MIN                                       00008970
               MOVE 43884 TO WS-MAX                                     00008980
               MOVE 0.2051 TO WS-RATE                                   00008990
               IF VP-STATE NOT = 'A'                                    00009000
                   MOVE 'VP0002' TO VP-RESULT                           00009010
               ELSE IF VP-CHANNEL NOT = 'D'                             00009020
                   MOVE 'VP0003' TO VP-RESULT                           00009030
               ELSE IF VP-AMOUNT < WS-MIN                               00009040
                    OR VP-AMOUNT > WS-MAX                               00009050
                   MOVE 'VP0004' TO VP-RESULT                           00009060
               ELSE                                                     00009070
                   MOVE WS-RATE TO VP-RATE                              00009080
               END-IF END-IF END-IF                                     00009090
             WHEN 063                                                   00009100
               MOVE 854 TO WS-MIN                                       00009110
               MOVE 43928 TO WS-MAX                                     00009120
               MOVE 0.2062 TO WS-RATE                                   00009130
               IF VP-STATE NOT = 'A'                                    00009140
                   MOVE 'VP0002' TO VP-RESULT                           00009150
               ELSE IF VP-CHANNEL NOT = 'S'                             00009160
                   MOVE 'VP0003' TO VP-RESULT                           00009170
               ELSE IF VP-AMOUNT < WS-MIN                               00009180
                    OR VP-AMOUNT > WS-MAX                               00009190
                   MOVE 'VP0004' TO VP-RESULT                           00009200
               ELSE                                                     00009210
                   MOVE WS-RATE TO VP-RATE                              00009220
               END-IF END-IF END-IF                                     00009230
             WHEN 064                                                   00009240
               MOVE 861 TO WS-MIN                                       00009250
               MOVE 43972 TO WS-MAX                                     00009260
               MOVE 0.2073 TO WS-RATE                                   00009270
               IF VP-STATE NOT = 'A'                                    00009280
                   MOVE 'VP0002' TO VP-RESULT                           00009290
               ELSE IF VP-CHANNEL NOT = 'T'                             00009300
                   MOVE 'VP0003' TO VP-RESULT                           00009310
               ELSE IF VP-AMOUNT < WS-MIN                               00009320
                    OR VP-AMOUNT > WS-MAX                               00009330
                   MOVE 'VP0004' TO VP-RESULT                           00009340
               ELSE                                                     00009350
                   MOVE WS-RATE TO VP-RATE                              00009360
               END-IF END-IF END-IF                                     00009370
             WHEN 065                                                   00009380
               MOVE 868 TO WS-MIN                                       00009390
               MOVE 44016 TO WS-MAX                                     00009400
               MOVE 0.2084 TO WS-RATE                                   00009410
               IF VP-STATE NOT = 'A'                                    00009420
                   MOVE 'VP0002' TO VP-RESULT                           00009430
               ELSE IF VP-CHANNEL NOT = 'D'                             00009440
                   MOVE 'VP0003' TO VP-RESULT                           00009450
               ELSE IF VP-AMOUNT < WS-MIN                               00009460
                    OR VP-AMOUNT > WS-MAX                               00009470
                   MOVE 'VP0004' TO VP-RESULT                           00009480
               ELSE                                                     00009490
                   MOVE WS-RATE TO VP-RATE                              00009500
               END-IF END-IF END-IF                                     00009510
             WHEN 066                                                   00009520
               MOVE 875 TO WS-MIN                                       00009530
               MOVE 44060 TO WS-MAX                                     00009540
               MOVE 0.2095 TO WS-RATE                                   00009550
               IF VP-STATE NOT = 'A'                                    00009560
                   MOVE 'VP0002' TO VP-RESULT                           00009570
               ELSE IF VP-CHANNEL NOT = 'S'                             00009580
                   MOVE 'VP0003' TO VP-RESULT                           00009590
               ELSE IF VP-AMOUNT < WS-MIN                               00009600
                    OR VP-AMOUNT > WS-MAX                               00009610
                   MOVE 'VP0004' TO VP-RESULT                           00009620
               ELSE                                                     00009630
                   MOVE WS-RATE TO VP-RATE                              00009640
               END-IF END-IF END-IF                                     00009650
             WHEN 067                                                   00009660
               MOVE 882 TO WS-MIN                                       00009670
               MOVE 44104 TO WS-MAX                                     00009680
               MOVE 0.2106 TO WS-RATE                                   00009690
               IF VP-STATE NOT = 'A'                                    00009700
                   MOVE 'VP0002' TO VP-RESULT                           00009710
               ELSE IF VP-CHANNEL NOT = 'T'                             00009720
                   MOVE 'VP0003' TO VP-RESULT                           00009730
               ELSE IF VP-AMOUNT < WS-MIN                               00009740
                    OR VP-AMOUNT > WS-MAX                               00009750
                   MOVE 'VP0004' TO VP-RESULT                           00009760
               ELSE                                                     00009770
                   MOVE WS-RATE TO VP-RATE                              00009780
               END-IF END-IF END-IF                                     00009790
             WHEN 068                                                   00009800
               MOVE 889 TO WS-MIN                                       00009810
               MOVE 44148 TO WS-MAX                                     00009820
               MOVE 0.2117 TO WS-RATE                                   00009830
               IF VP-STATE NOT = 'A'                                    00009840
                   MOVE 'VP0002' TO VP-RESULT                           00009850
               ELSE IF VP-CHANNEL NOT = 'D'                             00009860
                   MOVE 'VP0003' TO VP-RESULT                           00009870
               ELSE IF VP-AMOUNT < WS-MIN                               00009880
                    OR VP-AMOUNT > WS-MAX                               00009890
                   MOVE 'VP0004' TO VP-RESULT                           00009900
               ELSE                                                     00009910
                   MOVE WS-RATE TO VP-RATE                              00009920
               END-IF END-IF END-IF                                     00009930
             WHEN 069                                                   00009940
               MOVE 896 TO WS-MIN                                       00009950
               MOVE 44192 TO WS-MAX                                     00009960
               MOVE 0.2128 TO WS-RATE                                   00009970
               IF VP-STATE NOT = 'A'                                    00009980
                   MOVE 'VP0002' TO VP-RESULT                           00009990
               ELSE IF VP-CHANNEL NOT = 'S'                             00010000
                   MOVE 'VP0003' TO VP-RESULT                           00010010
               ELSE IF VP-AMOUNT < WS-MIN                               00010020
                    OR VP-AMOUNT > WS-MAX                               00010030
                   MOVE 'VP0004' TO VP-RESULT                           00010040
               ELSE                                                     00010050
                   MOVE WS-RATE TO VP-RATE                              00010060
               END-IF END-IF END-IF                                     00010070
             WHEN 070                                                   00010080
               MOVE 903 TO WS-MIN                                       00010090
               MOVE 44236 TO WS-MAX                                     00010100
               MOVE 0.2139 TO WS-RATE                                   00010110
               IF VP-STATE NOT = 'A'                                    00010120
                   MOVE 'VP0002' TO VP-RESULT                           00010130
               ELSE IF VP-CHANNEL NOT = 'T'                             00010140
                   MOVE 'VP0003' TO VP-RESULT                           00010150
               ELSE IF VP-AMOUNT < WS-MIN                               00010160
                    OR VP-AMOUNT > WS-MAX                               00010170
                   MOVE 'VP0004' TO VP-RESULT                           00010180
               ELSE                                                     00010190
                   MOVE WS-RATE TO VP-RATE                              00010200
               END-IF END-IF END-IF                                     00010210
             WHEN 071                                                   00010220
               MOVE 910 TO WS-MIN                                       00010230
               MOVE 44280 TO WS-MAX                                     00010240
               MOVE 0.2150 TO WS-RATE                                   00010250
               IF VP-STATE NOT = 'A'                                    00010260
                   MOVE 'VP0002' TO VP-RESULT                           00010270
               ELSE IF VP-CHANNEL NOT = 'D'                             00010280
                   MOVE 'VP0003' TO VP-RESULT                           00010290
               ELSE IF VP-AMOUNT < WS-MIN                               00010300
                    OR VP-AMOUNT > WS-MAX                               00010310
                   MOVE 'VP0004' TO VP-RESULT                           00010320
               ELSE                                                     00010330
                   MOVE WS-RATE TO VP-RATE                              00010340
               END-IF END-IF END-IF                                     00010350
             WHEN 072                                                   00010360
               MOVE 917 TO WS-MIN                                       00010370
               MOVE 44324 TO WS-MAX                                     00010380
               MOVE 0.2161 TO WS-RATE                                   00010390
               IF VP-STATE NOT = 'A'                                    00010400
                   MOVE 'VP0002' TO VP-RESULT                           00010410
               ELSE IF VP-CHANNEL NOT = 'S'                             00010420
                   MOVE 'VP0003' TO VP-RESULT                           00010430
               ELSE IF VP-AMOUNT < WS-MIN                               00010440
                    OR VP-AMOUNT > WS-MAX                               00010450
                   MOVE 'VP0004' TO VP-RESULT                           00010460
               ELSE                                                     00010470
                   MOVE WS-RATE TO VP-RATE                              00010480
               END-IF END-IF END-IF                                     00010490
             WHEN 073                                                   00010500
               MOVE 924 TO WS-MIN                                       00010510
               MOVE 44368 TO WS-MAX                                     00010520
               MOVE 0.2172 TO WS-RATE                                   00010530
               IF VP-STATE NOT = 'A'                                    00010540
                   MOVE 'VP0002' TO VP-RESULT                           00010550
               ELSE IF VP-CHANNEL NOT = 'T'                             00010560
                   MOVE 'VP0003' TO VP-RESULT                           00010570
               ELSE IF VP-AMOUNT < WS-MIN                               00010580
                    OR VP-AMOUNT > WS-MAX                               00010590
                   MOVE 'VP0004' TO VP-RESULT                           00010600
               ELSE                                                     00010610
                   MOVE WS-RATE TO VP-RATE                              00010620
               END-IF END-IF END-IF                                     00010630
             WHEN 074                                                   00010640
               MOVE 931 TO WS-MIN                                       00010650
               MOVE 44412 TO WS-MAX                                     00010660
               MOVE 0.2183 TO WS-RATE                                   00010670
               IF VP-STATE NOT = 'A'                                    00010680
                   MOVE 'VP0002' TO VP-RESULT                           00010690
               ELSE IF VP-CHANNEL NOT = 'D'                             00010700
                   MOVE 'VP0003' TO VP-RESULT                           00010710
               ELSE IF VP-AMOUNT < WS-MIN                               00010720
                    OR VP-AMOUNT > WS-MAX                               00010730
                   MOVE 'VP0004' TO VP-RESULT                           00010740
               ELSE                                                     00010750
                   MOVE WS-RATE TO VP-RATE                              00010760
               END-IF END-IF END-IF                                     00010770
             WHEN 075                                                   00010780
               MOVE 938 TO WS-MIN                                       00010790
               MOVE 44456 TO WS-MAX                                     00010800
               MOVE 0.2194 TO WS-RATE                                   00010810
               IF VP-STATE NOT = 'A'                                    00010820
                   MOVE 'VP0002' TO VP-RESULT                           00010830
               ELSE IF VP-CHANNEL NOT = 'S'                             00010840
                   MOVE 'VP0003' TO VP-RESULT                           00010850
               ELSE IF VP-AMOUNT < WS-MIN                               00010860
                    OR VP-AMOUNT > WS-MAX                               00010870
                   MOVE 'VP0004' TO VP-RESULT                           00010880
               ELSE                                                     00010890
                   MOVE WS-RATE TO VP-RATE                              00010900
               END-IF END-IF END-IF                                     00010910
             WHEN 076                                                   00010920
               MOVE 945 TO WS-MIN                                       00010930
               MOVE 44500 TO WS-MAX                                     00010940
               MOVE 0.2205 TO WS-RATE                                   00010950
               IF VP-STATE NOT = 'A'                                    00010960
                   MOVE 'VP0002' TO VP-RESULT                           00010970
               ELSE IF VP-CHANNEL NOT = 'T'                             00010980
                   MOVE 'VP0003' TO VP-RESULT                           00010990
               ELSE IF VP-AMOUNT < WS-MIN                               00011000
                    OR VP-AMOUNT > WS-MAX                               00011010
                   MOVE 'VP0004' TO VP-RESULT                           00011020
               ELSE                                                     00011030
                   MOVE WS-RATE TO VP-RATE                              00011040
               END-IF END-IF END-IF                                     00011050
             WHEN 077                                                   00011060
               MOVE 952 TO WS-MIN                                       00011070
               MOVE 44544 TO WS-MAX                                     00011080
               MOVE 0.2216 TO WS-RATE                                   00011090
               IF VP-STATE NOT = 'A'                                    00011100
                   MOVE 'VP0002' TO VP-RESULT                           00011110
               ELSE IF VP-CHANNEL NOT = 'D'                             00011120
                   MOVE 'VP0003' TO VP-RESULT                           00011130
               ELSE IF VP-AMOUNT < WS-MIN                               00011140
                    OR VP-AMOUNT > WS-MAX                               00011150
                   MOVE 'VP0004' TO VP-RESULT                           00011160
               ELSE                                                     00011170
                   MOVE WS-RATE TO VP-RATE                              00011180
               END-IF END-IF END-IF                                     00011190
             WHEN 078                                                   00011200
               MOVE 959 TO WS-MIN                                       00011210
               MOVE 44588 TO WS-MAX                                     00011220
               MOVE 0.2227 TO WS-RATE                                   00011230
               IF VP-STATE NOT = 'A'                                    00011240
                   MOVE 'VP0002' TO VP-RESULT                           00011250
               ELSE IF VP-CHANNEL NOT = 'S'                             00011260
                   MOVE 'VP0003' TO VP-RESULT                           00011270
               ELSE IF VP-AMOUNT < WS-MIN                               00011280
                    OR VP-AMOUNT > WS-MAX                               00011290
                   MOVE 'VP0004' TO VP-RESULT                           00011300
               ELSE                                                     00011310
                   MOVE WS-RATE TO VP-RATE                              00011320
               END-IF END-IF END-IF                                     00011330
             WHEN 079                                                   00011340
               MOVE 966 TO WS-MIN                                       00011350
               MOVE 44632 TO WS-MAX                                     00011360
               MOVE 0.2238 TO WS-RATE                                   00011370
               IF VP-STATE NOT = 'A'                                    00011380
                   MOVE 'VP0002' TO VP-RESULT                           00011390
               ELSE IF VP-CHANNEL NOT = 'T'                             00011400
                   MOVE 'VP0003' TO VP-RESULT                           00011410
               ELSE IF VP-AMOUNT < WS-MIN                               00011420
                    OR VP-AMOUNT > WS-MAX                               00011430
                   MOVE 'VP0004' TO VP-RESULT                           00011440
               ELSE                                                     00011450
                   MOVE WS-RATE TO VP-RATE                              00011460
               END-IF END-IF END-IF                                     00011470
             WHEN 080                                                   00011480
               MOVE 973 TO WS-MIN                                       00011490
               MOVE 44676 TO WS-MAX                                     00011500
               MOVE 0.2249 TO WS-RATE                                   00011510
               IF VP-STATE NOT = 'A'                                    00011520
                   MOVE 'VP0002' TO VP-RESULT                           00011530
               ELSE IF VP-CHANNEL NOT = 'D'                             00011540
                   MOVE 'VP0003' TO VP-RESULT                           00011550
               ELSE IF VP-AMOUNT < WS-MIN                               00011560
                    OR VP-AMOUNT > WS-MAX                               00011570
                   MOVE 'VP0004' TO VP-RESULT                           00011580
               ELSE                                                     00011590
                   MOVE WS-RATE TO VP-RATE                              00011600
               END-IF END-IF END-IF                                     00011610
             WHEN 081                                                   00011620
               MOVE 980 TO WS-MIN                                       00011630
               MOVE 44720 TO WS-MAX                                     00011640
               MOVE 0.2260 TO WS-RATE                                   00011650
               IF VP-STATE NOT = 'A'                                    00011660
                   MOVE 'VP0002' TO VP-RESULT                           00011670
               ELSE IF VP-CHANNEL NOT = 'S'                             00011680
                   MOVE 'VP0003' TO VP-RESULT                           00011690
               ELSE IF VP-AMOUNT < WS-MIN                               00011700
                    OR VP-AMOUNT > WS-MAX                               00011710
                   MOVE 'VP0004' TO VP-RESULT                           00011720
               ELSE                                                     00011730
                   MOVE WS-RATE TO VP-RATE                              00011740
               END-IF END-IF END-IF                                     00011750
             WHEN 082                                                   00011760
               MOVE 987 TO WS-MIN                                       00011770
               MOVE 44764 TO WS-MAX                                     00011780
               MOVE 0.2271 TO WS-RATE                                   00011790
               IF VP-STATE NOT = 'A'                                    00011800
                   MOVE 'VP0002' TO VP-RESULT                           00011810
               ELSE IF VP-CHANNEL NOT = 'T'                             00011820
                   MOVE 'VP0003' TO VP-RESULT                           00011830
               ELSE IF VP-AMOUNT < WS-MIN                               00011840
                    OR VP-AMOUNT > WS-MAX                               00011850
                   MOVE 'VP0004' TO VP-RESULT                           00011860
               ELSE                                                     00011870
                   MOVE WS-RATE TO VP-RATE                              00011880
               END-IF END-IF END-IF                                     00011890
             WHEN 083                                                   00011900
               MOVE 994 TO WS-MIN                                       00011910
               MOVE 44808 TO WS-MAX                                     00011920
               MOVE 0.2282 TO WS-RATE                                   00011930
               IF VP-STATE NOT = 'A'                                    00011940
                   MOVE 'VP0002' TO VP-RESULT                           00011950
               ELSE IF VP-CHANNEL NOT = 'D'                             00011960
                   MOVE 'VP0003' TO VP-RESULT                           00011970
               ELSE IF VP-AMOUNT < WS-MIN                               00011980
                    OR VP-AMOUNT > WS-MAX                               00011990
                   MOVE 'VP0004' TO VP-RESULT                           00012000
               ELSE                                                     00012010
                   MOVE WS-RATE TO VP-RATE                              00012020
               END-IF END-IF END-IF                                     00012030
             WHEN 084                                                   00012040
               MOVE 1 TO WS-MIN                                         00012050
               MOVE 43852 TO WS-MAX                                     00012060
               MOVE 0.2293 TO WS-RATE                                   00012070
               IF VP-STATE NOT = 'A'                                    00012080
                   MOVE 'VP0002' TO VP-RESULT                           00012090
               ELSE IF VP-CHANNEL NOT = 'S'                             00012100
                   MOVE 'VP0003' TO VP-RESULT                           00012110
               ELSE IF VP-AMOUNT < WS-MIN                               00012120
                    OR VP-AMOUNT > WS-MAX                               00012130
                   MOVE 'VP0004' TO VP-RESULT                           00012140
               ELSE                                                     00012150
                   MOVE WS-RATE TO VP-RATE                              00012160
               END-IF END-IF END-IF                                     00012170
             WHEN 085                                                   00012180
               MOVE 8 TO WS-MIN                                         00012190
               MOVE 43896 TO WS-MAX                                     00012200
               MOVE 0.2304 TO WS-RATE                                   00012210
               IF VP-STATE NOT = 'A'                                    00012220
                   MOVE 'VP0002' TO VP-RESULT                           00012230
               ELSE IF VP-CHANNEL NOT = 'T'                             00012240
                   MOVE 'VP0003' TO VP-RESULT                           00012250
               ELSE IF VP-AMOUNT < WS-MIN                               00012260
                    OR VP-AMOUNT > WS-MAX                               00012270
                   MOVE 'VP0004' TO VP-RESULT                           00012280
               ELSE                                                     00012290
                   MOVE WS-RATE TO VP-RATE                              00012300
               END-IF END-IF END-IF                                     00012310
             WHEN 086                                                   00012320
               MOVE 15 TO WS-MIN                                        00012330
               MOVE 43940 TO WS-MAX                                     00012340
               MOVE 0.2315 TO WS-RATE                                   00012350
               IF VP-STATE NOT = 'A'                                    00012360
                   MOVE 'VP0002' TO VP-RESULT                           00012370
               ELSE IF VP-CHANNEL NOT = 'D'                             00012380
                   MOVE 'VP0003' TO VP-RESULT                           00012390
               ELSE IF VP-AMOUNT < WS-MIN                               00012400
                    OR VP-AMOUNT > WS-MAX                               00012410
                   MOVE 'VP0004' TO VP-RESULT                           00012420
               ELSE                                                     00012430
                   MOVE WS-RATE TO VP-RATE                              00012440
               END-IF END-IF END-IF                                     00012450
             WHEN 087                                                   00012460
               MOVE 22 TO WS-MIN                                        00012470
               MOVE 43984 TO WS-MAX                                     00012480
               MOVE 0.2326 TO WS-RATE                                   00012490
               IF VP-STATE NOT = 'A'                                    00012500
                   MOVE 'VP0002' TO VP-RESULT                           00012510
               ELSE IF VP-CHANNEL NOT = 'S'                             00012520
                   MOVE 'VP0003' TO VP-RESULT                           00012530
               ELSE IF VP-AMOUNT < WS-MIN                               00012540
                    OR VP-AMOUNT > WS-MAX                               00012550
                   MOVE 'VP0004' TO VP-RESULT                           00012560
               ELSE                                                     00012570
                   MOVE WS-RATE TO VP-RATE                              00012580
               END-IF END-IF END-IF                                     00012590
             WHEN 088                                                   00012600
               MOVE 29 TO WS-MIN                                        00012610
               MOVE 44028 TO WS-MAX                                     00012620
               MOVE 0.2337 TO WS-RATE                                   00012630
               IF VP-STATE NOT = 'A'                                    00012640
                   MOVE 'VP0002' TO VP-RESULT                           00012650
               ELSE IF VP-CHANNEL NOT = 'T'                             00012660
                   MOVE 'VP0003' TO VP-RESULT                           00012670
               ELSE IF VP-AMOUNT < WS-MIN                               00012680
                    OR VP-AMOUNT > WS-MAX                               00012690
                   MOVE 'VP0004' TO VP-RESULT                           00012700
               ELSE                                                     00012710
                   MOVE WS-RATE TO VP-RATE                              00012720
               END-IF END-IF END-IF                                     00012730
             WHEN 089                                                   00012740
               MOVE 36 TO WS-MIN                                        00012750
               MOVE 44072 TO WS-MAX                                     00012760
               MOVE 0.2348 TO WS-RATE                                   00012770
               IF VP-STATE NOT = 'A'                                    00012780
                   MOVE 'VP0002' TO VP-RESULT                           00012790
               ELSE IF VP-CHANNEL NOT = 'D'                             00012800
                   MOVE 'VP0003' TO VP-RESULT                           00012810
               ELSE IF VP-AMOUNT < WS-MIN                               00012820
                    OR VP-AMOUNT > WS-MAX                               00012830
                   MOVE 'VP0004' TO VP-RESULT                           00012840
               ELSE                                                     00012850
                   MOVE WS-RATE TO VP-RATE                              00012860
               END-IF END-IF END-IF                                     00012870
             WHEN 090                                                   00012880
               MOVE 43 TO WS-MIN                                        00012890
               MOVE 44116 TO WS-MAX                                     00012900
               MOVE 0.2359 TO WS-RATE                                   00012910
               IF VP-STATE NOT = 'A'                                    00012920
                   MOVE 'VP0002' TO VP-RESULT                           00012930
               ELSE IF VP-CHANNEL NOT = 'S'                             00012940
                   MOVE 'VP0003' TO VP-RESULT                           00012950
               ELSE IF VP-AMOUNT < WS-MIN                               00012960
                    OR VP-AMOUNT > WS-MAX                               00012970
                   MOVE 'VP0004' TO VP-RESULT                           00012980
               ELSE                                                     00012990
                   MOVE WS-RATE TO VP-RATE                              00013000
               END-IF END-IF END-IF                                     00013010
             WHEN 091                                                   00013020
               MOVE 50 TO WS-MIN                                        00013030
               MOVE 44160 TO WS-MAX                                     00013040
               MOVE 0.2370 TO WS-RATE                                   00013050
               IF VP-STATE NOT = 'A'                                    00013060
                   MOVE 'VP0002' TO VP-RESULT                           00013070
               ELSE IF VP-CHANNEL NOT = 'T'                             00013080
                   MOVE 'VP0003' TO VP-RESULT                           00013090
               ELSE IF VP-AMOUNT < WS-MIN                               00013100
                    OR VP-AMOUNT > WS-MAX                               00013110
                   MOVE 'VP0004' TO VP-RESULT                           00013120
               ELSE                                                     00013130
                   MOVE WS-RATE TO VP-RATE                              00013140
               END-IF END-IF END-IF                                     00013150
             WHEN 092                                                   00013160
               MOVE 57 TO WS-MIN                                        00013170
               MOVE 44204 TO WS-MAX                                     00013180
               MOVE 0.2381 TO WS-RATE                                   00013190
               IF VP-STATE NOT = 'A'                                    00013200
                   MOVE 'VP0002' TO VP-RESULT                           00013210
               ELSE IF VP-CHANNEL NOT = 'D'                             00013220
                   MOVE 'VP0003' TO VP-RESULT                           00013230
               ELSE IF VP-AMOUNT < WS-MIN                               00013240
                    OR VP-AMOUNT > WS-MAX                               00013250
                   MOVE 'VP0004' TO VP-RESULT                           00013260
               ELSE                                                     00013270
                   MOVE WS-RATE TO VP-RATE                              00013280
               END-IF END-IF END-IF                                     00013290
             WHEN 093                                                   00013300
               MOVE 64 TO WS-MIN                                        00013310
               MOVE 44248 TO WS-MAX                                     00013320
               MOVE 0.2392 TO WS-RATE                                   00013330
               IF VP-STATE NOT = 'A'                                    00013340
                   MOVE 'VP0002' TO VP-RESULT                           00013350
               ELSE IF VP-CHANNEL NOT = 'S'                             00013360
                   MOVE 'VP0003' TO VP-RESULT                           00013370
               ELSE IF VP-AMOUNT < WS-MIN                               00013380
                    OR VP-AMOUNT > WS-MAX                               00013390
                   MOVE 'VP0004' TO VP-RESULT                           00013400
               ELSE                                                     00013410
                   MOVE WS-RATE TO VP-RATE                              00013420
               END-IF END-IF END-IF                                     00013430
             WHEN 094                                                   00013440
               MOVE 71 TO WS-MIN                                        00013450
               MOVE 44292 TO WS-MAX                                     00013460
               MOVE 0.2403 TO WS-RATE                                   00013470
               IF VP-STATE NOT = 'A'                                    00013480
                   MOVE 'VP0002' TO VP-RESULT                           00013490
               ELSE IF VP-CHANNEL NOT = 'T'                             00013500
                   MOVE 'VP0003' TO VP-RESULT                           00013510
               ELSE IF VP-AMOUNT < WS-MIN                               00013520
                    OR VP-AMOUNT > WS-MAX                               00013530
                   MOVE 'VP0004' TO VP-RESULT                           00013540
               ELSE                                                     00013550
                   MOVE WS-RATE TO VP-RATE                              00013560
               END-IF END-IF END-IF                                     00013570
             WHEN 095                                                   00013580
               MOVE 78 TO WS-MIN                                        00013590
               MOVE 44336 TO WS-MAX                                     00013600
               MOVE 0.2414 TO WS-RATE                                   00013610
               IF VP-STATE NOT = 'A'                                    00013620
                   MOVE 'VP0002' TO VP-RESULT                           00013630
               ELSE IF VP-CHANNEL NOT = 'D'                             00013640
                   MOVE 'VP0003' TO VP-RESULT                           00013650
               ELSE IF VP-AMOUNT < WS-MIN                               00013660
                    OR VP-AMOUNT > WS-MAX                               00013670
                   MOVE 'VP0004' TO VP-RESULT                           00013680
               ELSE                                                     00013690
                   MOVE WS-RATE TO VP-RATE                              00013700
               END-IF END-IF END-IF                                     00013710
             WHEN 096                                                   00013720
               MOVE 85 TO WS-MIN                                        00013730
               MOVE 44380 TO WS-MAX                                     00013740
               MOVE 0.2425 TO WS-RATE                                   00013750
               IF VP-STATE NOT = 'A'                                    00013760
                   MOVE 'VP0002' TO VP-RESULT                           00013770
               ELSE IF VP-CHANNEL NOT = 'S'                             00013780
                   MOVE 'VP0003' TO VP-RESULT                           00013790
               ELSE IF VP-AMOUNT < WS-MIN                               00013800
                    OR VP-AMOUNT > WS-MAX                               00013810
                   MOVE 'VP0004' TO VP-RESULT                           00013820
               ELSE                                                     00013830
                   MOVE WS-RATE TO VP-RATE                              00013840
               END-IF END-IF END-IF                                     00013850
             WHEN 097                                                   00013860
               MOVE 92 TO WS-MIN                                        00013870
               MOVE 44424 TO WS-MAX                                     00013880
               MOVE 0.2436 TO WS-RATE                                   00013890
               IF VP-STATE NOT = 'A'                                    00013900
                   MOVE 'VP0002' TO VP-RESULT                           00013910
               ELSE IF VP-CHANNEL NOT = 'T'                             00013920
                   MOVE 'VP0003' TO VP-RESULT                           00013930
               ELSE IF VP-AMOUNT < WS-MIN                               00013940
                    OR VP-AMOUNT > WS-MAX                               00013950
                   MOVE 'VP0004' TO VP-RESULT                           00013960
               ELSE                                                     00013970
                   MOVE WS-RATE TO VP-RATE                              00013980
               END-IF END-IF END-IF                                     00013990
             WHEN 098                                                   00014000
               MOVE 99 TO WS-MIN                                        00014010
               MOVE 44468 TO WS-MAX                                     00014020
               MOVE 0.2447 TO WS-RATE                                   00014030
               IF VP-STATE NOT = 'A'                                    00014040
                   MOVE 'VP0002' TO VP-RESULT                           00014050
               ELSE IF VP-CHANNEL NOT = 'D'                             00014060
                   MOVE 'VP0003' TO VP-RESULT                           00014070
               ELSE IF VP-AMOUNT < WS-MIN                               00014080
                    OR VP-AMOUNT > WS-MAX                               00014090
                   MOVE 'VP0004' TO VP-RESULT                           00014100
               ELSE                                                     00014110
                   MOVE WS-RATE TO VP-RATE                              00014120
               END-IF END-IF END-IF                                     00014130
             WHEN 099                                                   00014140
               MOVE 106 TO WS-MIN                                       00014150
               MOVE 44512 TO WS-MAX                                     00014160
               MOVE 0.2458 TO WS-RATE                                   00014170
               IF VP-STATE NOT = 'A'                                    00014180
                   MOVE 'VP0002' TO VP-RESULT                           00014190
               ELSE IF VP-CHANNEL NOT = 'S'                             00014200
                   MOVE 'VP0003' TO VP-RESULT                           00014210
               ELSE IF VP-AMOUNT < WS-MIN                               00014220
                    OR VP-AMOUNT > WS-MAX                               00014230
                   MOVE 'VP0004' TO VP-RESULT                           00014240
               ELSE                                                     00014250
                   MOVE WS-RATE TO VP-RATE                              00014260
               END-IF END-IF END-IF                                     00014270
             WHEN 100                                                   00014280
               MOVE 113 TO WS-MIN                                       00014290
               MOVE 44556 TO WS-MAX                                     00014300
               MOVE 0.2469 TO WS-RATE                                   00014310
               IF VP-STATE NOT = 'A'                                    00014320
                   MOVE 'VP0002' TO VP-RESULT                           00014330
               ELSE IF VP-CHANNEL NOT = 'T'                             00014340
                   MOVE 'VP0003' TO VP-RESULT                           00014350
               ELSE IF VP-AMOUNT < WS-MIN                               00014360
                    OR VP-AMOUNT > WS-MAX                               00014370
                   MOVE 'VP0004' TO VP-RESULT                           00014380
               ELSE                                                     00014390
                   MOVE WS-RATE TO VP-RATE                              00014400
               END-IF END-IF END-IF                                     00014410
             WHEN 101                                                   00014420
               MOVE 120 TO WS-MIN                                       00014430
               MOVE 44600 TO WS-MAX                                     00014440
               MOVE 0.2480 TO WS-RATE                                   00014450
               IF VP-STATE NOT = 'A'                                    00014460
                   MOVE 'VP0002' TO VP-RESULT                           00014470
               ELSE IF VP-CHANNEL NOT = 'D'                             00014480
                   MOVE 'VP0003' TO VP-RESULT                           00014490
               ELSE IF VP-AMOUNT < WS-MIN                               00014500
                    OR VP-AMOUNT > WS-MAX                               00014510
                   MOVE 'VP0004' TO VP-RESULT                           00014520
               ELSE                                                     00014530
                   MOVE WS-RATE TO VP-RATE                              00014540
               END-IF END-IF END-IF                                     00014550
             WHEN 102                                                   00014560
               MOVE 127 TO WS-MIN                                       00014570
               MOVE 44644 TO WS-MAX                                     00014580
               MOVE 0.2491 TO WS-RATE                                   00014590
               IF VP-STATE NOT = 'A'                                    00014600
                   MOVE 'VP0002' TO VP-RESULT                           00014610
               ELSE IF VP-CHANNEL NOT = 'S'                             00014620
                   MOVE 'VP0003' TO VP-RESULT                           00014630
               ELSE IF VP-AMOUNT < WS-MIN                               00014640
                    OR VP-AMOUNT > WS-MAX                               00014650
                   MOVE 'VP0004' TO VP-RESULT                           00014660
               ELSE                                                     00014670
                   MOVE WS-RATE TO VP-RATE                              00014680
               END-IF END-IF END-IF                                     00014690
             WHEN 103                                                   00014700
               MOVE 134 TO WS-MIN                                       00014710
               MOVE 44688 TO WS-MAX                                     00014720
               MOVE 0.2502 TO WS-RATE                                   00014730
               IF VP-STATE NOT = 'A'                                    00014740
                   MOVE 'VP0002' TO VP-RESULT                           00014750
               ELSE IF VP-CHANNEL NOT = 'T'                             00014760
                   MOVE 'VP0003' TO VP-RESULT                           00014770
               ELSE IF VP-AMOUNT < WS-MIN                               00014780
                    OR VP-AMOUNT > WS-MAX                               00014790
                   MOVE 'VP0004' TO VP-RESULT                           00014800
               ELSE                                                     00014810
                   MOVE WS-RATE TO VP-RATE                              00014820
               END-IF END-IF END-IF                                     00014830
             WHEN 104                                                   00014840
               MOVE 141 TO WS-MIN                                       00014850
               MOVE 44732 TO WS-MAX                                     00014860
               MOVE 0.2513 TO WS-RATE                                   00014870
               IF VP-STATE NOT = 'A'                                    00014880
                   MOVE 'VP0002' TO VP-RESULT                           00014890
               ELSE IF VP-CHANNEL NOT = 'D'                             00014900
                   MOVE 'VP0003' TO VP-RESULT                           00014910
               ELSE IF VP-AMOUNT < WS-MIN                               00014920
                    OR VP-AMOUNT > WS-MAX                               00014930
                   MOVE 'VP0004' TO VP-RESULT                           00014940
               ELSE                                                     00014950
                   MOVE WS-RATE TO VP-RATE                              00014960
               END-IF END-IF END-IF                                     00014970
             WHEN 105                                                   00014980
               MOVE 148 TO WS-MIN                                       00014990
               MOVE 44776 TO WS-MAX                                     00015000
               MOVE 0.2524 TO WS-RATE                                   00015010
               IF VP-STATE NOT = 'A'                                    00015020
                   MOVE 'VP0002' TO VP-RESULT                           00015030
               ELSE IF VP-CHANNEL NOT = 'S'                             00015040
                   MOVE 'VP0003' TO VP-RESULT                           00015050
               ELSE IF VP-AMOUNT < WS-MIN                               00015060
                    OR VP-AMOUNT > WS-MAX                               00015070
                   MOVE 'VP0004' TO VP-RESULT                           00015080
               ELSE                                                     00015090
                   MOVE WS-RATE TO VP-RATE                              00015100
               END-IF END-IF END-IF                                     00015110
             WHEN OTHER                                                 00015120
               MOVE 'VP0006' TO VP-RESULT                               00015130
           END-EVALUATE.                                                00015140
       2000-PARAMETRO.                                                  00015150
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00015160
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00015170
             FROM SYNTH.AI_POLICY                                       00015180
             WHERE POLICY_ID = :VP-POLICY                               00015190
               AND SEGMENT = :VP-SEGMENT                                00015200
           END-EXEC                                                     00015210
           EVALUATE SQLCODE                                             00015220
             WHEN ZERO                                                  00015230
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00015240
                   MOVE 'VP0004' TO VP-RESULT                           00015250
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00015260
             WHEN 100                                                   00015270
               MOVE 'VP0006' TO VP-RESULT                               00015280
             WHEN OTHER                                                 00015290
               MOVE 'VP0007' TO VP-RESULT                               00015300
           END-EVALUATE.                                                00015310
