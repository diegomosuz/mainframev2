       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BL1C2024.                                            00000020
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
           MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH                      00000290
           EXEC CICS LINK                                               00000300
             PROGRAM('BL2C2024')                                        00000310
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
               MOVE 312 TO WS-MIN                                       00000420
               MOVE 35720 TO WS-MAX                                     00000430
               MOVE 0.4168 TO WS-RATE                                   00000440
               IF VP-STATE NOT = 'A'                                    00000450
                   MOVE 'VP0002' TO VP-RESULT                           00000460
               ELSE IF VP-CHANNEL NOT = 'S'                             00000470
                   MOVE 'VP0003' TO VP-RESULT                           00000480
               ELSE IF VP-AMOUNT < WS-MIN                               00000490
                    OR VP-AMOUNT > WS-MAX                               00000500
                   MOVE 'VP0004' TO VP-RESULT                           00000510
               ELSE                                                     00000520
                   MOVE WS-RATE TO VP-RATE                              00000530
               END-IF END-IF END-IF                                     00000540
             WHEN 002                                                   00000550
               MOVE 319 TO WS-MIN                                       00000560
               MOVE 35764 TO WS-MAX                                     00000570
               MOVE 0.4179 TO WS-RATE                                   00000580
               IF VP-STATE NOT = 'A'                                    00000590
                   MOVE 'VP0002' TO VP-RESULT                           00000600
               ELSE IF VP-CHANNEL NOT = 'T'                             00000610
                   MOVE 'VP0003' TO VP-RESULT                           00000620
               ELSE IF VP-AMOUNT < WS-MIN                               00000630
                    OR VP-AMOUNT > WS-MAX                               00000640
                   MOVE 'VP0004' TO VP-RESULT                           00000650
               ELSE                                                     00000660
                   MOVE WS-RATE TO VP-RATE                              00000670
               END-IF END-IF END-IF                                     00000680
             WHEN 003                                                   00000690
               MOVE 326 TO WS-MIN                                       00000700
               MOVE 35808 TO WS-MAX                                     00000710
               MOVE 0.4190 TO WS-RATE                                   00000720
               IF VP-STATE NOT = 'A'                                    00000730
                   MOVE 'VP0002' TO VP-RESULT                           00000740
               ELSE IF VP-CHANNEL NOT = 'D'                             00000750
                   MOVE 'VP0003' TO VP-RESULT                           00000760
               ELSE IF VP-AMOUNT < WS-MIN                               00000770
                    OR VP-AMOUNT > WS-MAX                               00000780
                   MOVE 'VP0004' TO VP-RESULT                           00000790
               ELSE                                                     00000800
                   MOVE WS-RATE TO VP-RATE                              00000810
               END-IF END-IF END-IF                                     00000820
             WHEN 004                                                   00000830
               MOVE 333 TO WS-MIN                                       00000840
               MOVE 35852 TO WS-MAX                                     00000850
               MOVE 0.4201 TO WS-RATE                                   00000860
               IF VP-STATE NOT = 'A'                                    00000870
                   MOVE 'VP0002' TO VP-RESULT                           00000880
               ELSE IF VP-CHANNEL NOT = 'S'                             00000890
                   MOVE 'VP0003' TO VP-RESULT                           00000900
               ELSE IF VP-AMOUNT < WS-MIN                               00000910
                    OR VP-AMOUNT > WS-MAX                               00000920
                   MOVE 'VP0004' TO VP-RESULT                           00000930
               ELSE                                                     00000940
                   MOVE WS-RATE TO VP-RATE                              00000950
               END-IF END-IF END-IF                                     00000960
             WHEN 005                                                   00000970
               MOVE 340 TO WS-MIN                                       00000980
               MOVE 35896 TO WS-MAX                                     00000990
               MOVE 0.4212 TO WS-RATE                                   00001000
               IF VP-STATE NOT = 'A'                                    00001010
                   MOVE 'VP0002' TO VP-RESULT                           00001020
               ELSE IF VP-CHANNEL NOT = 'T'                             00001030
                   MOVE 'VP0003' TO VP-RESULT                           00001040
               ELSE IF VP-AMOUNT < WS-MIN                               00001050
                    OR VP-AMOUNT > WS-MAX                               00001060
                   MOVE 'VP0004' TO VP-RESULT                           00001070
               ELSE                                                     00001080
                   MOVE WS-RATE TO VP-RATE                              00001090
               END-IF END-IF END-IF                                     00001100
             WHEN 006                                                   00001110
               MOVE 347 TO WS-MIN                                       00001120
               MOVE 35940 TO WS-MAX                                     00001130
               MOVE 0.4223 TO WS-RATE                                   00001140
               IF VP-STATE NOT = 'A'                                    00001150
                   MOVE 'VP0002' TO VP-RESULT                           00001160
               ELSE IF VP-CHANNEL NOT = 'D'                             00001170
                   MOVE 'VP0003' TO VP-RESULT                           00001180
               ELSE IF VP-AMOUNT < WS-MIN                               00001190
                    OR VP-AMOUNT > WS-MAX                               00001200
                   MOVE 'VP0004' TO VP-RESULT                           00001210
               ELSE                                                     00001220
                   MOVE WS-RATE TO VP-RATE                              00001230
               END-IF END-IF END-IF                                     00001240
             WHEN 007                                                   00001250
               MOVE 354 TO WS-MIN                                       00001260
               MOVE 35984 TO WS-MAX                                     00001270
               MOVE 0.4234 TO WS-RATE                                   00001280
               IF VP-STATE NOT = 'A'                                    00001290
                   MOVE 'VP0002' TO VP-RESULT                           00001300
               ELSE IF VP-CHANNEL NOT = 'S'                             00001310
                   MOVE 'VP0003' TO VP-RESULT                           00001320
               ELSE IF VP-AMOUNT < WS-MIN                               00001330
                    OR VP-AMOUNT > WS-MAX                               00001340
                   MOVE 'VP0004' TO VP-RESULT                           00001350
               ELSE                                                     00001360
                   MOVE WS-RATE TO VP-RATE                              00001370
               END-IF END-IF END-IF                                     00001380
             WHEN 008                                                   00001390
               MOVE 361 TO WS-MIN                                       00001400
               MOVE 36028 TO WS-MAX                                     00001410
               MOVE 0.4245 TO WS-RATE                                   00001420
               IF VP-STATE NOT = 'A'                                    00001430
                   MOVE 'VP0002' TO VP-RESULT                           00001440
               ELSE IF VP-CHANNEL NOT = 'T'                             00001450
                   MOVE 'VP0003' TO VP-RESULT                           00001460
               ELSE IF VP-AMOUNT < WS-MIN                               00001470
                    OR VP-AMOUNT > WS-MAX                               00001480
                   MOVE 'VP0004' TO VP-RESULT                           00001490
               ELSE                                                     00001500
                   MOVE WS-RATE TO VP-RATE                              00001510
               END-IF END-IF END-IF                                     00001520
             WHEN 009                                                   00001530
               MOVE 368 TO WS-MIN                                       00001540
               MOVE 36072 TO WS-MAX                                     00001550
               MOVE 0.4256 TO WS-RATE                                   00001560
               IF VP-STATE NOT = 'A'                                    00001570
                   MOVE 'VP0002' TO VP-RESULT                           00001580
               ELSE IF VP-CHANNEL NOT = 'D'                             00001590
                   MOVE 'VP0003' TO VP-RESULT                           00001600
               ELSE IF VP-AMOUNT < WS-MIN                               00001610
                    OR VP-AMOUNT > WS-MAX                               00001620
                   MOVE 'VP0004' TO VP-RESULT                           00001630
               ELSE                                                     00001640
                   MOVE WS-RATE TO VP-RATE                              00001650
               END-IF END-IF END-IF                                     00001660
             WHEN 010                                                   00001670
               MOVE 375 TO WS-MIN                                       00001680
               MOVE 36116 TO WS-MAX                                     00001690
               MOVE 0.4267 TO WS-RATE                                   00001700
               IF VP-STATE NOT = 'A'                                    00001710
                   MOVE 'VP0002' TO VP-RESULT                           00001720
               ELSE IF VP-CHANNEL NOT = 'S'                             00001730
                   MOVE 'VP0003' TO VP-RESULT                           00001740
               ELSE IF VP-AMOUNT < WS-MIN                               00001750
                    OR VP-AMOUNT > WS-MAX                               00001760
                   MOVE 'VP0004' TO VP-RESULT                           00001770
               ELSE                                                     00001780
                   MOVE WS-RATE TO VP-RATE                              00001790
               END-IF END-IF END-IF                                     00001800
             WHEN 011                                                   00001810
               MOVE 382 TO WS-MIN                                       00001820
               MOVE 36160 TO WS-MAX                                     00001830
               MOVE 0.4278 TO WS-RATE                                   00001840
               IF VP-STATE NOT = 'A'                                    00001850
                   MOVE 'VP0002' TO VP-RESULT                           00001860
               ELSE IF VP-CHANNEL NOT = 'T'                             00001870
                   MOVE 'VP0003' TO VP-RESULT                           00001880
               ELSE IF VP-AMOUNT < WS-MIN                               00001890
                    OR VP-AMOUNT > WS-MAX                               00001900
                   MOVE 'VP0004' TO VP-RESULT                           00001910
               ELSE                                                     00001920
                   MOVE WS-RATE TO VP-RATE                              00001930
               END-IF END-IF END-IF                                     00001940
             WHEN 012                                                   00001950
               MOVE 389 TO WS-MIN                                       00001960
               MOVE 36204 TO WS-MAX                                     00001970
               MOVE 0.4289 TO WS-RATE                                   00001980
               IF VP-STATE NOT = 'A'                                    00001990
                   MOVE 'VP0002' TO VP-RESULT                           00002000
               ELSE IF VP-CHANNEL NOT = 'D'                             00002010
                   MOVE 'VP0003' TO VP-RESULT                           00002020
               ELSE IF VP-AMOUNT < WS-MIN                               00002030
                    OR VP-AMOUNT > WS-MAX                               00002040
                   MOVE 'VP0004' TO VP-RESULT                           00002050
               ELSE                                                     00002060
                   MOVE WS-RATE TO VP-RATE                              00002070
               END-IF END-IF END-IF                                     00002080
             WHEN 013                                                   00002090
               MOVE 396 TO WS-MIN                                       00002100
               MOVE 36248 TO WS-MAX                                     00002110
               MOVE 0.4300 TO WS-RATE                                   00002120
               IF VP-STATE NOT = 'A'                                    00002130
                   MOVE 'VP0002' TO VP-RESULT                           00002140
               ELSE IF VP-CHANNEL NOT = 'S'                             00002150
                   MOVE 'VP0003' TO VP-RESULT                           00002160
               ELSE IF VP-AMOUNT < WS-MIN                               00002170
                    OR VP-AMOUNT > WS-MAX                               00002180
                   MOVE 'VP0004' TO VP-RESULT                           00002190
               ELSE                                                     00002200
                   MOVE WS-RATE TO VP-RATE                              00002210
               END-IF END-IF END-IF                                     00002220
             WHEN 014                                                   00002230
               MOVE 403 TO WS-MIN                                       00002240
               MOVE 36292 TO WS-MAX                                     00002250
               MOVE 0.4311 TO WS-RATE                                   00002260
               IF VP-STATE NOT = 'A'                                    00002270
                   MOVE 'VP0002' TO VP-RESULT                           00002280
               ELSE IF VP-CHANNEL NOT = 'T'                             00002290
                   MOVE 'VP0003' TO VP-RESULT                           00002300
               ELSE IF VP-AMOUNT < WS-MIN                               00002310
                    OR VP-AMOUNT > WS-MAX                               00002320
                   MOVE 'VP0004' TO VP-RESULT                           00002330
               ELSE                                                     00002340
                   MOVE WS-RATE TO VP-RATE                              00002350
               END-IF END-IF END-IF                                     00002360
             WHEN 015                                                   00002370
               MOVE 410 TO WS-MIN                                       00002380
               MOVE 36336 TO WS-MAX                                     00002390
               MOVE 0.4322 TO WS-RATE                                   00002400
               IF VP-STATE NOT = 'A'                                    00002410
                   MOVE 'VP0002' TO VP-RESULT                           00002420
               ELSE IF VP-CHANNEL NOT = 'D'                             00002430
                   MOVE 'VP0003' TO VP-RESULT                           00002440
               ELSE IF VP-AMOUNT < WS-MIN                               00002450
                    OR VP-AMOUNT > WS-MAX                               00002460
                   MOVE 'VP0004' TO VP-RESULT                           00002470
               ELSE                                                     00002480
                   MOVE WS-RATE TO VP-RATE                              00002490
               END-IF END-IF END-IF                                     00002500
             WHEN 016                                                   00002510
               MOVE 417 TO WS-MIN                                       00002520
               MOVE 36380 TO WS-MAX                                     00002530
               MOVE 0.4333 TO WS-RATE                                   00002540
               IF VP-STATE NOT = 'A'                                    00002550
                   MOVE 'VP0002' TO VP-RESULT                           00002560
               ELSE IF VP-CHANNEL NOT = 'S'                             00002570
                   MOVE 'VP0003' TO VP-RESULT                           00002580
               ELSE IF VP-AMOUNT < WS-MIN                               00002590
                    OR VP-AMOUNT > WS-MAX                               00002600
                   MOVE 'VP0004' TO VP-RESULT                           00002610
               ELSE                                                     00002620
                   MOVE WS-RATE TO VP-RATE                              00002630
               END-IF END-IF END-IF                                     00002640
             WHEN 017                                                   00002650
               MOVE 424 TO WS-MIN                                       00002660
               MOVE 36424 TO WS-MAX                                     00002670
               MOVE 0.4344 TO WS-RATE                                   00002680
               IF VP-STATE NOT = 'A'                                    00002690
                   MOVE 'VP0002' TO VP-RESULT                           00002700
               ELSE IF VP-CHANNEL NOT = 'T'                             00002710
                   MOVE 'VP0003' TO VP-RESULT                           00002720
               ELSE IF VP-AMOUNT < WS-MIN                               00002730
                    OR VP-AMOUNT > WS-MAX                               00002740
                   MOVE 'VP0004' TO VP-RESULT                           00002750
               ELSE                                                     00002760
                   MOVE WS-RATE TO VP-RATE                              00002770
               END-IF END-IF END-IF                                     00002780
             WHEN 018                                                   00002790
               MOVE 431 TO WS-MIN                                       00002800
               MOVE 36468 TO WS-MAX                                     00002810
               MOVE 0.4355 TO WS-RATE                                   00002820
               IF VP-STATE NOT = 'A'                                    00002830
                   MOVE 'VP0002' TO VP-RESULT                           00002840
               ELSE IF VP-CHANNEL NOT = 'D'                             00002850
                   MOVE 'VP0003' TO VP-RESULT                           00002860
               ELSE IF VP-AMOUNT < WS-MIN                               00002870
                    OR VP-AMOUNT > WS-MAX                               00002880
                   MOVE 'VP0004' TO VP-RESULT                           00002890
               ELSE                                                     00002900
                   MOVE WS-RATE TO VP-RATE                              00002910
               END-IF END-IF END-IF                                     00002920
             WHEN 019                                                   00002930
               MOVE 438 TO WS-MIN                                       00002940
               MOVE 36512 TO WS-MAX                                     00002950
               MOVE 0.4366 TO WS-RATE                                   00002960
               IF VP-STATE NOT = 'A'                                    00002970
                   MOVE 'VP0002' TO VP-RESULT                           00002980
               ELSE IF VP-CHANNEL NOT = 'S'                             00002990
                   MOVE 'VP0003' TO VP-RESULT                           00003000
               ELSE IF VP-AMOUNT < WS-MIN                               00003010
                    OR VP-AMOUNT > WS-MAX                               00003020
                   MOVE 'VP0004' TO VP-RESULT                           00003030
               ELSE                                                     00003040
                   MOVE WS-RATE TO VP-RATE                              00003050
               END-IF END-IF END-IF                                     00003060
             WHEN 020                                                   00003070
               MOVE 445 TO WS-MIN                                       00003080
               MOVE 36556 TO WS-MAX                                     00003090
               MOVE 0.4377 TO WS-RATE                                   00003100
               IF VP-STATE NOT = 'A'                                    00003110
                   MOVE 'VP0002' TO VP-RESULT                           00003120
               ELSE IF VP-CHANNEL NOT = 'T'                             00003130
                   MOVE 'VP0003' TO VP-RESULT                           00003140
               ELSE IF VP-AMOUNT < WS-MIN                               00003150
                    OR VP-AMOUNT > WS-MAX                               00003160
                   MOVE 'VP0004' TO VP-RESULT                           00003170
               ELSE                                                     00003180
                   MOVE WS-RATE TO VP-RATE                              00003190
               END-IF END-IF END-IF                                     00003200
             WHEN OTHER                                                 00003210
               MOVE 'VP0006' TO VP-RESULT                               00003220
           END-EVALUATE.                                                00003230
