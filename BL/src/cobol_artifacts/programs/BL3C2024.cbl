       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BL3C2024.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE CATALOGO                      00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY BLNC2024.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'BL002024' TO VP-POLICY                             00000210
           END-IF                                                       00000220
           IF VP-AMOUNT < ZERO                                          00000230
               MOVE 'VP0001' TO VP-RESULT                               00000240
               GOBACK                                                   00000250
           END-IF                                                       00000260
           PERFORM 1000-DECISION                                        00000270
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000280
           CALL 'BL4C2024' USING DFHCOMMAREA                            00000290
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000300
           GOBACK.                                                      00000310
       1000-DECISION.                                                   00000320
           EVALUATE VP-SEGMENT                                          00000330
             WHEN 001                                                   00000340
               MOVE 312 TO WS-MIN                                       00000350
               MOVE 35720 TO WS-MAX                                     00000360
               MOVE 0.4168 TO WS-RATE                                   00000370
               IF VP-STATE NOT = 'A'                                    00000380
                   MOVE 'VP0002' TO VP-RESULT                           00000390
               ELSE IF VP-CHANNEL NOT = 'S'                             00000400
                   MOVE 'VP0003' TO VP-RESULT                           00000410
               ELSE IF VP-AMOUNT < WS-MIN                               00000420
                    OR VP-AMOUNT > WS-MAX                               00000430
                   MOVE 'VP0004' TO VP-RESULT                           00000440
               ELSE                                                     00000450
                   MOVE WS-RATE TO VP-RATE                              00000460
               END-IF END-IF END-IF                                     00000470
             WHEN 002                                                   00000480
               MOVE 319 TO WS-MIN                                       00000490
               MOVE 35764 TO WS-MAX                                     00000500
               MOVE 0.4179 TO WS-RATE                                   00000510
               IF VP-STATE NOT = 'A'                                    00000520
                   MOVE 'VP0002' TO VP-RESULT                           00000530
               ELSE IF VP-CHANNEL NOT = 'T'                             00000540
                   MOVE 'VP0003' TO VP-RESULT                           00000550
               ELSE IF VP-AMOUNT < WS-MIN                               00000560
                    OR VP-AMOUNT > WS-MAX                               00000570
                   MOVE 'VP0004' TO VP-RESULT                           00000580
               ELSE                                                     00000590
                   MOVE WS-RATE TO VP-RATE                              00000600
               END-IF END-IF END-IF                                     00000610
             WHEN 003                                                   00000620
               MOVE 326 TO WS-MIN                                       00000630
               MOVE 35808 TO WS-MAX                                     00000640
               MOVE 0.4190 TO WS-RATE                                   00000650
               IF VP-STATE NOT = 'A'                                    00000660
                   MOVE 'VP0002' TO VP-RESULT                           00000670
               ELSE IF VP-CHANNEL NOT = 'D'                             00000680
                   MOVE 'VP0003' TO VP-RESULT                           00000690
               ELSE IF VP-AMOUNT < WS-MIN                               00000700
                    OR VP-AMOUNT > WS-MAX                               00000710
                   MOVE 'VP0004' TO VP-RESULT                           00000720
               ELSE                                                     00000730
                   MOVE WS-RATE TO VP-RATE                              00000740
               END-IF END-IF END-IF                                     00000750
             WHEN 004                                                   00000760
               MOVE 333 TO WS-MIN                                       00000770
               MOVE 35852 TO WS-MAX                                     00000780
               MOVE 0.4201 TO WS-RATE                                   00000790
               IF VP-STATE NOT = 'A'                                    00000800
                   MOVE 'VP0002' TO VP-RESULT                           00000810
               ELSE IF VP-CHANNEL NOT = 'S'                             00000820
                   MOVE 'VP0003' TO VP-RESULT                           00000830
               ELSE IF VP-AMOUNT < WS-MIN                               00000840
                    OR VP-AMOUNT > WS-MAX                               00000850
                   MOVE 'VP0004' TO VP-RESULT                           00000860
               ELSE                                                     00000870
                   MOVE WS-RATE TO VP-RATE                              00000880
               END-IF END-IF END-IF                                     00000890
             WHEN 005                                                   00000900
               MOVE 340 TO WS-MIN                                       00000910
               MOVE 35896 TO WS-MAX                                     00000920
               MOVE 0.4212 TO WS-RATE                                   00000930
               IF VP-STATE NOT = 'A'                                    00000940
                   MOVE 'VP0002' TO VP-RESULT                           00000950
               ELSE IF VP-CHANNEL NOT = 'T'                             00000960
                   MOVE 'VP0003' TO VP-RESULT                           00000970
               ELSE IF VP-AMOUNT < WS-MIN                               00000980
                    OR VP-AMOUNT > WS-MAX                               00000990
                   MOVE 'VP0004' TO VP-RESULT                           00001000
               ELSE                                                     00001010
                   MOVE WS-RATE TO VP-RATE                              00001020
               END-IF END-IF END-IF                                     00001030
             WHEN 006                                                   00001040
               MOVE 347 TO WS-MIN                                       00001050
               MOVE 35940 TO WS-MAX                                     00001060
               MOVE 0.4223 TO WS-RATE                                   00001070
               IF VP-STATE NOT = 'A'                                    00001080
                   MOVE 'VP0002' TO VP-RESULT                           00001090
               ELSE IF VP-CHANNEL NOT = 'D'                             00001100
                   MOVE 'VP0003' TO VP-RESULT                           00001110
               ELSE IF VP-AMOUNT < WS-MIN                               00001120
                    OR VP-AMOUNT > WS-MAX                               00001130
                   MOVE 'VP0004' TO VP-RESULT                           00001140
               ELSE                                                     00001150
                   MOVE WS-RATE TO VP-RATE                              00001160
               END-IF END-IF END-IF                                     00001170
             WHEN 007                                                   00001180
               MOVE 354 TO WS-MIN                                       00001190
               MOVE 35984 TO WS-MAX                                     00001200
               MOVE 0.4234 TO WS-RATE                                   00001210
               IF VP-STATE NOT = 'A'                                    00001220
                   MOVE 'VP0002' TO VP-RESULT                           00001230
               ELSE IF VP-CHANNEL NOT = 'S'                             00001240
                   MOVE 'VP0003' TO VP-RESULT                           00001250
               ELSE IF VP-AMOUNT < WS-MIN                               00001260
                    OR VP-AMOUNT > WS-MAX                               00001270
                   MOVE 'VP0004' TO VP-RESULT                           00001280
               ELSE                                                     00001290
                   MOVE WS-RATE TO VP-RATE                              00001300
               END-IF END-IF END-IF                                     00001310
             WHEN 008                                                   00001320
               MOVE 361 TO WS-MIN                                       00001330
               MOVE 36028 TO WS-MAX                                     00001340
               MOVE 0.4245 TO WS-RATE                                   00001350
               IF VP-STATE NOT = 'A'                                    00001360
                   MOVE 'VP0002' TO VP-RESULT                           00001370
               ELSE IF VP-CHANNEL NOT = 'T'                             00001380
                   MOVE 'VP0003' TO VP-RESULT                           00001390
               ELSE IF VP-AMOUNT < WS-MIN                               00001400
                    OR VP-AMOUNT > WS-MAX                               00001410
                   MOVE 'VP0004' TO VP-RESULT                           00001420
               ELSE                                                     00001430
                   MOVE WS-RATE TO VP-RATE                              00001440
               END-IF END-IF END-IF                                     00001450
             WHEN 009                                                   00001460
               MOVE 368 TO WS-MIN                                       00001470
               MOVE 36072 TO WS-MAX                                     00001480
               MOVE 0.4256 TO WS-RATE                                   00001490
               IF VP-STATE NOT = 'A'                                    00001500
                   MOVE 'VP0002' TO VP-RESULT                           00001510
               ELSE IF VP-CHANNEL NOT = 'D'                             00001520
                   MOVE 'VP0003' TO VP-RESULT                           00001530
               ELSE IF VP-AMOUNT < WS-MIN                               00001540
                    OR VP-AMOUNT > WS-MAX                               00001550
                   MOVE 'VP0004' TO VP-RESULT                           00001560
               ELSE                                                     00001570
                   MOVE WS-RATE TO VP-RATE                              00001580
               END-IF END-IF END-IF                                     00001590
             WHEN 010                                                   00001600
               MOVE 375 TO WS-MIN                                       00001610
               MOVE 36116 TO WS-MAX                                     00001620
               MOVE 0.4267 TO WS-RATE                                   00001630
               IF VP-STATE NOT = 'A'                                    00001640
                   MOVE 'VP0002' TO VP-RESULT                           00001650
               ELSE IF VP-CHANNEL NOT = 'S'                             00001660
                   MOVE 'VP0003' TO VP-RESULT                           00001670
               ELSE IF VP-AMOUNT < WS-MIN                               00001680
                    OR VP-AMOUNT > WS-MAX                               00001690
                   MOVE 'VP0004' TO VP-RESULT                           00001700
               ELSE                                                     00001710
                   MOVE WS-RATE TO VP-RATE                              00001720
               END-IF END-IF END-IF                                     00001730
             WHEN 011                                                   00001740
               MOVE 382 TO WS-MIN                                       00001750
               MOVE 36160 TO WS-MAX                                     00001760
               MOVE 0.4278 TO WS-RATE                                   00001770
               IF VP-STATE NOT = 'A'                                    00001780
                   MOVE 'VP0002' TO VP-RESULT                           00001790
               ELSE IF VP-CHANNEL NOT = 'T'                             00001800
                   MOVE 'VP0003' TO VP-RESULT                           00001810
               ELSE IF VP-AMOUNT < WS-MIN                               00001820
                    OR VP-AMOUNT > WS-MAX                               00001830
                   MOVE 'VP0004' TO VP-RESULT                           00001840
               ELSE                                                     00001850
                   MOVE WS-RATE TO VP-RATE                              00001860
               END-IF END-IF END-IF                                     00001870
             WHEN 012                                                   00001880
               MOVE 389 TO WS-MIN                                       00001890
               MOVE 36204 TO WS-MAX                                     00001900
               MOVE 0.4289 TO WS-RATE                                   00001910
               IF VP-STATE NOT = 'A'                                    00001920
                   MOVE 'VP0002' TO VP-RESULT                           00001930
               ELSE IF VP-CHANNEL NOT = 'D'                             00001940
                   MOVE 'VP0003' TO VP-RESULT                           00001950
               ELSE IF VP-AMOUNT < WS-MIN                               00001960
                    OR VP-AMOUNT > WS-MAX                               00001970
                   MOVE 'VP0004' TO VP-RESULT                           00001980
               ELSE                                                     00001990
                   MOVE WS-RATE TO VP-RATE                              00002000
               END-IF END-IF END-IF                                     00002010
             WHEN 013                                                   00002020
               MOVE 396 TO WS-MIN                                       00002030
               MOVE 36248 TO WS-MAX                                     00002040
               MOVE 0.4300 TO WS-RATE                                   00002050
               IF VP-STATE NOT = 'A'                                    00002060
                   MOVE 'VP0002' TO VP-RESULT                           00002070
               ELSE IF VP-CHANNEL NOT = 'S'                             00002080
                   MOVE 'VP0003' TO VP-RESULT                           00002090
               ELSE IF VP-AMOUNT < WS-MIN                               00002100
                    OR VP-AMOUNT > WS-MAX                               00002110
                   MOVE 'VP0004' TO VP-RESULT                           00002120
               ELSE                                                     00002130
                   MOVE WS-RATE TO VP-RATE                              00002140
               END-IF END-IF END-IF                                     00002150
             WHEN 014                                                   00002160
               MOVE 403 TO WS-MIN                                       00002170
               MOVE 36292 TO WS-MAX                                     00002180
               MOVE 0.4311 TO WS-RATE                                   00002190
               IF VP-STATE NOT = 'A'                                    00002200
                   MOVE 'VP0002' TO VP-RESULT                           00002210
               ELSE IF VP-CHANNEL NOT = 'T'                             00002220
                   MOVE 'VP0003' TO VP-RESULT                           00002230
               ELSE IF VP-AMOUNT < WS-MIN                               00002240
                    OR VP-AMOUNT > WS-MAX                               00002250
                   MOVE 'VP0004' TO VP-RESULT                           00002260
               ELSE                                                     00002270
                   MOVE WS-RATE TO VP-RATE                              00002280
               END-IF END-IF END-IF                                     00002290
             WHEN 015                                                   00002300
               MOVE 410 TO WS-MIN                                       00002310
               MOVE 36336 TO WS-MAX                                     00002320
               MOVE 0.4322 TO WS-RATE                                   00002330
               IF VP-STATE NOT = 'A'                                    00002340
                   MOVE 'VP0002' TO VP-RESULT                           00002350
               ELSE IF VP-CHANNEL NOT = 'D'                             00002360
                   MOVE 'VP0003' TO VP-RESULT                           00002370
               ELSE IF VP-AMOUNT < WS-MIN                               00002380
                    OR VP-AMOUNT > WS-MAX                               00002390
                   MOVE 'VP0004' TO VP-RESULT                           00002400
               ELSE                                                     00002410
                   MOVE WS-RATE TO VP-RATE                              00002420
               END-IF END-IF END-IF                                     00002430
             WHEN 016                                                   00002440
               MOVE 417 TO WS-MIN                                       00002450
               MOVE 36380 TO WS-MAX                                     00002460
               MOVE 0.4333 TO WS-RATE                                   00002470
               IF VP-STATE NOT = 'A'                                    00002480
                   MOVE 'VP0002' TO VP-RESULT                           00002490
               ELSE IF VP-CHANNEL NOT = 'S'                             00002500
                   MOVE 'VP0003' TO VP-RESULT                           00002510
               ELSE IF VP-AMOUNT < WS-MIN                               00002520
                    OR VP-AMOUNT > WS-MAX                               00002530
                   MOVE 'VP0004' TO VP-RESULT                           00002540
               ELSE                                                     00002550
                   MOVE WS-RATE TO VP-RATE                              00002560
               END-IF END-IF END-IF                                     00002570
             WHEN 017                                                   00002580
               MOVE 424 TO WS-MIN                                       00002590
               MOVE 36424 TO WS-MAX                                     00002600
               MOVE 0.4344 TO WS-RATE                                   00002610
               IF VP-STATE NOT = 'A'                                    00002620
                   MOVE 'VP0002' TO VP-RESULT                           00002630
               ELSE IF VP-CHANNEL NOT = 'T'                             00002640
                   MOVE 'VP0003' TO VP-RESULT                           00002650
               ELSE IF VP-AMOUNT < WS-MIN                               00002660
                    OR VP-AMOUNT > WS-MAX                               00002670
                   MOVE 'VP0004' TO VP-RESULT                           00002680
               ELSE                                                     00002690
                   MOVE WS-RATE TO VP-RATE                              00002700
               END-IF END-IF END-IF                                     00002710
             WHEN 018                                                   00002720
               MOVE 431 TO WS-MIN                                       00002730
               MOVE 36468 TO WS-MAX                                     00002740
               MOVE 0.4355 TO WS-RATE                                   00002750
               IF VP-STATE NOT = 'A'                                    00002760
                   MOVE 'VP0002' TO VP-RESULT                           00002770
               ELSE IF VP-CHANNEL NOT = 'D'                             00002780
                   MOVE 'VP0003' TO VP-RESULT                           00002790
               ELSE IF VP-AMOUNT < WS-MIN                               00002800
                    OR VP-AMOUNT > WS-MAX                               00002810
                   MOVE 'VP0004' TO VP-RESULT                           00002820
               ELSE                                                     00002830
                   MOVE WS-RATE TO VP-RATE                              00002840
               END-IF END-IF END-IF                                     00002850
             WHEN 019                                                   00002860
               MOVE 438 TO WS-MIN                                       00002870
               MOVE 36512 TO WS-MAX                                     00002880
               MOVE 0.4366 TO WS-RATE                                   00002890
               IF VP-STATE NOT = 'A'                                    00002900
                   MOVE 'VP0002' TO VP-RESULT                           00002910
               ELSE IF VP-CHANNEL NOT = 'S'                             00002920
                   MOVE 'VP0003' TO VP-RESULT                           00002930
               ELSE IF VP-AMOUNT < WS-MIN                               00002940
                    OR VP-AMOUNT > WS-MAX                               00002950
                   MOVE 'VP0004' TO VP-RESULT                           00002960
               ELSE                                                     00002970
                   MOVE WS-RATE TO VP-RATE                              00002980
               END-IF END-IF END-IF                                     00002990
             WHEN 020                                                   00003000
               MOVE 445 TO WS-MIN                                       00003010
               MOVE 36556 TO WS-MAX                                     00003020
               MOVE 0.4377 TO WS-RATE                                   00003030
               IF VP-STATE NOT = 'A'                                    00003040
                   MOVE 'VP0002' TO VP-RESULT                           00003050
               ELSE IF VP-CHANNEL NOT = 'T'                             00003060
                   MOVE 'VP0003' TO VP-RESULT                           00003070
               ELSE IF VP-AMOUNT < WS-MIN                               00003080
                    OR VP-AMOUNT > WS-MAX                               00003090
                   MOVE 'VP0004' TO VP-RESULT                           00003100
               ELSE                                                     00003110
                   MOVE WS-RATE TO VP-RATE                              00003120
               END-IF END-IF END-IF                                     00003130
             WHEN OTHER                                                 00003140
               MOVE 'VP0006' TO VP-RESULT                               00003150
           END-EVALUATE.                                                00003160
