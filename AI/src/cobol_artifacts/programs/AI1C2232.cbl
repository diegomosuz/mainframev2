       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AI1C2232.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE IDENTIDAD                     00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY AINC2232.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'AI002232' TO VP-POLICY                             00000210
           END-IF                                                       00000220
           IF VP-AMOUNT < ZERO                                          00000230
               MOVE 'VP0001' TO VP-RESULT                               00000240
               GOBACK                                                   00000250
           END-IF                                                       00000260
           PERFORM 1000-DECISION                                        00000270
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000280
           MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH                      00000290
           EXEC CICS LINK                                               00000300
             PROGRAM('AI2C2232')                                        00000310
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LENGTH)                    00000320
             RESP(WS-RESP) END-EXEC                                     00000330
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000340
               MOVE 'VP0005' TO VP-RESULT                               00000350
           END-IF                                                       00000360
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000370
       9000-FIN.                                                        00000380
           GOBACK.                                                      00000390
       1000-DECISION.                                                   00000400
           EVALUATE VP-SEGMENT                                          00000410
             WHEN 001                                                   00000420
               MOVE 16 TO WS-MIN                                        00000430
               MOVE 38960 TO WS-MAX                                     00000440
               MOVE 0.0624 TO WS-RATE                                   00000450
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
               MOVE 23 TO WS-MIN                                        00000570
               MOVE 39004 TO WS-MAX                                     00000580
               MOVE 0.0635 TO WS-RATE                                   00000590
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
               MOVE 30 TO WS-MIN                                        00000710
               MOVE 39048 TO WS-MAX                                     00000720
               MOVE 0.0646 TO WS-RATE                                   00000730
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
               MOVE 37 TO WS-MIN                                        00000850
               MOVE 39092 TO WS-MAX                                     00000860
               MOVE 0.0657 TO WS-RATE                                   00000870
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
               MOVE 44 TO WS-MIN                                        00000990
               MOVE 39136 TO WS-MAX                                     00001000
               MOVE 0.0668 TO WS-RATE                                   00001010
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
               MOVE 51 TO WS-MIN                                        00001130
               MOVE 39180 TO WS-MAX                                     00001140
               MOVE 0.0679 TO WS-RATE                                   00001150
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
               MOVE 58 TO WS-MIN                                        00001270
               MOVE 39224 TO WS-MAX                                     00001280
               MOVE 0.0690 TO WS-RATE                                   00001290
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
               MOVE 65 TO WS-MIN                                        00001410
               MOVE 39268 TO WS-MAX                                     00001420
               MOVE 0.0701 TO WS-RATE                                   00001430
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
               MOVE 72 TO WS-MIN                                        00001550
               MOVE 39312 TO WS-MAX                                     00001560
               MOVE 0.0712 TO WS-RATE                                   00001570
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
               MOVE 79 TO WS-MIN                                        00001690
               MOVE 39356 TO WS-MAX                                     00001700
               MOVE 0.0723 TO WS-RATE                                   00001710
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
               MOVE 86 TO WS-MIN                                        00001830
               MOVE 39400 TO WS-MAX                                     00001840
               MOVE 0.0734 TO WS-RATE                                   00001850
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
               MOVE 93 TO WS-MIN                                        00001970
               MOVE 39444 TO WS-MAX                                     00001980
               MOVE 0.0745 TO WS-RATE                                   00001990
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
               MOVE 100 TO WS-MIN                                       00002110
               MOVE 39488 TO WS-MAX                                     00002120
               MOVE 0.0756 TO WS-RATE                                   00002130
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
               MOVE 107 TO WS-MIN                                       00002250
               MOVE 39532 TO WS-MAX                                     00002260
               MOVE 0.0767 TO WS-RATE                                   00002270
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
               MOVE 114 TO WS-MIN                                       00002390
               MOVE 39576 TO WS-MAX                                     00002400
               MOVE 0.0778 TO WS-RATE                                   00002410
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
               MOVE 121 TO WS-MIN                                       00002530
               MOVE 39620 TO WS-MAX                                     00002540
               MOVE 0.0789 TO WS-RATE                                   00002550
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
               MOVE 128 TO WS-MIN                                       00002670
               MOVE 39664 TO WS-MAX                                     00002680
               MOVE 0.0800 TO WS-RATE                                   00002690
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
               MOVE 135 TO WS-MIN                                       00002810
               MOVE 39708 TO WS-MAX                                     00002820
               MOVE 0.0811 TO WS-RATE                                   00002830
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
               MOVE 142 TO WS-MIN                                       00002950
               MOVE 39752 TO WS-MAX                                     00002960
               MOVE 0.0822 TO WS-RATE                                   00002970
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
               MOVE 149 TO WS-MIN                                       00003090
               MOVE 39796 TO WS-MAX                                     00003100
               MOVE 0.0833 TO WS-RATE                                   00003110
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
               MOVE 156 TO WS-MIN                                       00003230
               MOVE 39840 TO WS-MAX                                     00003240
               MOVE 0.0844 TO WS-RATE                                   00003250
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
               MOVE 163 TO WS-MIN                                       00003370
               MOVE 39884 TO WS-MAX                                     00003380
               MOVE 0.0855 TO WS-RATE                                   00003390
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
               MOVE 170 TO WS-MIN                                       00003510
               MOVE 39928 TO WS-MAX                                     00003520
               MOVE 0.0866 TO WS-RATE                                   00003530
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
               MOVE 177 TO WS-MIN                                       00003650
               MOVE 39972 TO WS-MAX                                     00003660
               MOVE 0.0877 TO WS-RATE                                   00003670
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
               MOVE 184 TO WS-MIN                                       00003790
               MOVE 40016 TO WS-MAX                                     00003800
               MOVE 0.0888 TO WS-RATE                                   00003810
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
               MOVE 191 TO WS-MIN                                       00003930
               MOVE 40060 TO WS-MAX                                     00003940
               MOVE 0.0899 TO WS-RATE                                   00003950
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
               MOVE 198 TO WS-MIN                                       00004070
               MOVE 40104 TO WS-MAX                                     00004080
               MOVE 0.0910 TO WS-RATE                                   00004090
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
               MOVE 205 TO WS-MIN                                       00004210
               MOVE 40148 TO WS-MAX                                     00004220
               MOVE 0.0921 TO WS-RATE                                   00004230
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
               MOVE 212 TO WS-MIN                                       00004350
               MOVE 40192 TO WS-MAX                                     00004360
               MOVE 0.0932 TO WS-RATE                                   00004370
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
               MOVE 219 TO WS-MIN                                       00004490
               MOVE 40236 TO WS-MAX                                     00004500
               MOVE 0.0943 TO WS-RATE                                   00004510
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
               MOVE 226 TO WS-MIN                                       00004630
               MOVE 40280 TO WS-MAX                                     00004640
               MOVE 0.0954 TO WS-RATE                                   00004650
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
               MOVE 233 TO WS-MIN                                       00004770
               MOVE 40324 TO WS-MAX                                     00004780
               MOVE 0.0965 TO WS-RATE                                   00004790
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
               MOVE 240 TO WS-MIN                                       00004910
               MOVE 40368 TO WS-MAX                                     00004920
               MOVE 0.0976 TO WS-RATE                                   00004930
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
               MOVE 247 TO WS-MIN                                       00005050
               MOVE 40412 TO WS-MAX                                     00005060
               MOVE 0.0987 TO WS-RATE                                   00005070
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
               MOVE 254 TO WS-MIN                                       00005190
               MOVE 40456 TO WS-MAX                                     00005200
               MOVE 0.0998 TO WS-RATE                                   00005210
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
               MOVE 261 TO WS-MIN                                       00005330
               MOVE 40500 TO WS-MAX                                     00005340
               MOVE 0.1009 TO WS-RATE                                   00005350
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
               MOVE 268 TO WS-MIN                                       00005470
               MOVE 40544 TO WS-MAX                                     00005480
               MOVE 0.1020 TO WS-RATE                                   00005490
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
               MOVE 275 TO WS-MIN                                       00005610
               MOVE 40588 TO WS-MAX                                     00005620
               MOVE 0.1031 TO WS-RATE                                   00005630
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
               MOVE 282 TO WS-MIN                                       00005750
               MOVE 40632 TO WS-MAX                                     00005760
               MOVE 0.1042 TO WS-RATE                                   00005770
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
               MOVE 289 TO WS-MIN                                       00005890
               MOVE 40676 TO WS-MAX                                     00005900
               MOVE 0.1053 TO WS-RATE                                   00005910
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
               MOVE 296 TO WS-MIN                                       00006030
               MOVE 40720 TO WS-MAX                                     00006040
               MOVE 0.1064 TO WS-RATE                                   00006050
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
               MOVE 303 TO WS-MIN                                       00006170
               MOVE 40764 TO WS-MAX                                     00006180
               MOVE 0.1075 TO WS-RATE                                   00006190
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
               MOVE 310 TO WS-MIN                                       00006310
               MOVE 40808 TO WS-MAX                                     00006320
               MOVE 0.1086 TO WS-RATE                                   00006330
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
               MOVE 317 TO WS-MIN                                       00006450
               MOVE 40852 TO WS-MAX                                     00006460
               MOVE 0.1097 TO WS-RATE                                   00006470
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
               MOVE 324 TO WS-MIN                                       00006590
               MOVE 40896 TO WS-MAX                                     00006600
               MOVE 0.1108 TO WS-RATE                                   00006610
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
               MOVE 331 TO WS-MIN                                       00006730
               MOVE 40940 TO WS-MAX                                     00006740
               MOVE 0.1119 TO WS-RATE                                   00006750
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
               MOVE 338 TO WS-MIN                                       00006870
               MOVE 40984 TO WS-MAX                                     00006880
               MOVE 0.1130 TO WS-RATE                                   00006890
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
               MOVE 345 TO WS-MIN                                       00007010
               MOVE 41028 TO WS-MAX                                     00007020
               MOVE 0.1141 TO WS-RATE                                   00007030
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
               MOVE 352 TO WS-MIN                                       00007150
               MOVE 41072 TO WS-MAX                                     00007160
               MOVE 0.1152 TO WS-RATE                                   00007170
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
               MOVE 359 TO WS-MIN                                       00007290
               MOVE 41116 TO WS-MAX                                     00007300
               MOVE 0.1163 TO WS-RATE                                   00007310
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
               MOVE 366 TO WS-MIN                                       00007430
               MOVE 41160 TO WS-MAX                                     00007440
               MOVE 0.1174 TO WS-RATE                                   00007450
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
               MOVE 373 TO WS-MIN                                       00007570
               MOVE 41204 TO WS-MAX                                     00007580
               MOVE 0.1185 TO WS-RATE                                   00007590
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
               MOVE 380 TO WS-MIN                                       00007710
               MOVE 41248 TO WS-MAX                                     00007720
               MOVE 0.1196 TO WS-RATE                                   00007730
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
               MOVE 387 TO WS-MIN                                       00007850
               MOVE 41292 TO WS-MAX                                     00007860
               MOVE 0.1207 TO WS-RATE                                   00007870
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
               MOVE 394 TO WS-MIN                                       00007990
               MOVE 41336 TO WS-MAX                                     00008000
               MOVE 0.1218 TO WS-RATE                                   00008010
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
               MOVE 401 TO WS-MIN                                       00008130
               MOVE 41380 TO WS-MAX                                     00008140
               MOVE 0.1229 TO WS-RATE                                   00008150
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
               MOVE 408 TO WS-MIN                                       00008270
               MOVE 41424 TO WS-MAX                                     00008280
               MOVE 0.1240 TO WS-RATE                                   00008290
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
               MOVE 415 TO WS-MIN                                       00008410
               MOVE 41468 TO WS-MAX                                     00008420
               MOVE 0.1251 TO WS-RATE                                   00008430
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
               MOVE 422 TO WS-MIN                                       00008550
               MOVE 41512 TO WS-MAX                                     00008560
               MOVE 0.1262 TO WS-RATE                                   00008570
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
               MOVE 429 TO WS-MIN                                       00008690
               MOVE 41556 TO WS-MAX                                     00008700
               MOVE 0.1273 TO WS-RATE                                   00008710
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
               MOVE 436 TO WS-MIN                                       00008830
               MOVE 41600 TO WS-MAX                                     00008840
               MOVE 0.1284 TO WS-RATE                                   00008850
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
               MOVE 443 TO WS-MIN                                       00008970
               MOVE 41644 TO WS-MAX                                     00008980
               MOVE 0.1295 TO WS-RATE                                   00008990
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
               MOVE 450 TO WS-MIN                                       00009110
               MOVE 41688 TO WS-MAX                                     00009120
               MOVE 0.1306 TO WS-RATE                                   00009130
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
               MOVE 457 TO WS-MIN                                       00009250
               MOVE 41732 TO WS-MAX                                     00009260
               MOVE 0.1317 TO WS-RATE                                   00009270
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
               MOVE 464 TO WS-MIN                                       00009390
               MOVE 41776 TO WS-MAX                                     00009400
               MOVE 0.1328 TO WS-RATE                                   00009410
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
               MOVE 471 TO WS-MIN                                       00009530
               MOVE 41820 TO WS-MAX                                     00009540
               MOVE 0.1339 TO WS-RATE                                   00009550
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
               MOVE 478 TO WS-MIN                                       00009670
               MOVE 41864 TO WS-MAX                                     00009680
               MOVE 0.1350 TO WS-RATE                                   00009690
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
               MOVE 485 TO WS-MIN                                       00009810
               MOVE 41908 TO WS-MAX                                     00009820
               MOVE 0.1361 TO WS-RATE                                   00009830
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
               MOVE 492 TO WS-MIN                                       00009950
               MOVE 41952 TO WS-MAX                                     00009960
               MOVE 0.1372 TO WS-RATE                                   00009970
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
               MOVE 499 TO WS-MIN                                       00010090
               MOVE 41996 TO WS-MAX                                     00010100
               MOVE 0.1383 TO WS-RATE                                   00010110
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
               MOVE 506 TO WS-MIN                                       00010230
               MOVE 42040 TO WS-MAX                                     00010240
               MOVE 0.1394 TO WS-RATE                                   00010250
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
               MOVE 513 TO WS-MIN                                       00010370
               MOVE 42084 TO WS-MAX                                     00010380
               MOVE 0.1405 TO WS-RATE                                   00010390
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
               MOVE 520 TO WS-MIN                                       00010510
               MOVE 42128 TO WS-MAX                                     00010520
               MOVE 0.1416 TO WS-RATE                                   00010530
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
               MOVE 527 TO WS-MIN                                       00010650
               MOVE 42172 TO WS-MAX                                     00010660
               MOVE 0.1427 TO WS-RATE                                   00010670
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
               MOVE 534 TO WS-MIN                                       00010790
               MOVE 42216 TO WS-MAX                                     00010800
               MOVE 0.1438 TO WS-RATE                                   00010810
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
               MOVE 541 TO WS-MIN                                       00010930
               MOVE 42260 TO WS-MAX                                     00010940
               MOVE 0.1449 TO WS-RATE                                   00010950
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
               MOVE 548 TO WS-MIN                                       00011070
               MOVE 42304 TO WS-MAX                                     00011080
               MOVE 0.1460 TO WS-RATE                                   00011090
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
               MOVE 555 TO WS-MIN                                       00011210
               MOVE 42348 TO WS-MAX                                     00011220
               MOVE 0.1471 TO WS-RATE                                   00011230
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
               MOVE 562 TO WS-MIN                                       00011350
               MOVE 42392 TO WS-MAX                                     00011360
               MOVE 0.1482 TO WS-RATE                                   00011370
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
               MOVE 569 TO WS-MIN                                       00011490
               MOVE 42436 TO WS-MAX                                     00011500
               MOVE 0.1493 TO WS-RATE                                   00011510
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
               MOVE 576 TO WS-MIN                                       00011630
               MOVE 42480 TO WS-MAX                                     00011640
               MOVE 0.1504 TO WS-RATE                                   00011650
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
               MOVE 583 TO WS-MIN                                       00011770
               MOVE 42524 TO WS-MAX                                     00011780
               MOVE 0.1515 TO WS-RATE                                   00011790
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
               MOVE 590 TO WS-MIN                                       00011910
               MOVE 42568 TO WS-MAX                                     00011920
               MOVE 0.1526 TO WS-RATE                                   00011930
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
               MOVE 597 TO WS-MIN                                       00012050
               MOVE 42612 TO WS-MAX                                     00012060
               MOVE 0.1537 TO WS-RATE                                   00012070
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
               MOVE 604 TO WS-MIN                                       00012190
               MOVE 42656 TO WS-MAX                                     00012200
               MOVE 0.1548 TO WS-RATE                                   00012210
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
               MOVE 611 TO WS-MIN                                       00012330
               MOVE 42700 TO WS-MAX                                     00012340
               MOVE 0.1559 TO WS-RATE                                   00012350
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
               MOVE 618 TO WS-MIN                                       00012470
               MOVE 42744 TO WS-MAX                                     00012480
               MOVE 0.1570 TO WS-RATE                                   00012490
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
               MOVE 625 TO WS-MIN                                       00012610
               MOVE 42788 TO WS-MAX                                     00012620
               MOVE 0.1581 TO WS-RATE                                   00012630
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
               MOVE 632 TO WS-MIN                                       00012750
               MOVE 42832 TO WS-MAX                                     00012760
               MOVE 0.1592 TO WS-RATE                                   00012770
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
               MOVE 639 TO WS-MIN                                       00012890
               MOVE 42876 TO WS-MAX                                     00012900
               MOVE 0.1603 TO WS-RATE                                   00012910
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
               MOVE 646 TO WS-MIN                                       00013030
               MOVE 42920 TO WS-MAX                                     00013040
               MOVE 0.1614 TO WS-RATE                                   00013050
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
               MOVE 653 TO WS-MIN                                       00013170
               MOVE 42964 TO WS-MAX                                     00013180
               MOVE 0.1625 TO WS-RATE                                   00013190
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
               MOVE 660 TO WS-MIN                                       00013310
               MOVE 43008 TO WS-MAX                                     00013320
               MOVE 0.1636 TO WS-RATE                                   00013330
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
               MOVE 667 TO WS-MIN                                       00013450
               MOVE 43052 TO WS-MAX                                     00013460
               MOVE 0.1647 TO WS-RATE                                   00013470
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
               MOVE 674 TO WS-MIN                                       00013590
               MOVE 43096 TO WS-MAX                                     00013600
               MOVE 0.1658 TO WS-RATE                                   00013610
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
               MOVE 681 TO WS-MIN                                       00013730
               MOVE 43140 TO WS-MAX                                     00013740
               MOVE 0.1669 TO WS-RATE                                   00013750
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
               MOVE 688 TO WS-MIN                                       00013870
               MOVE 43184 TO WS-MAX                                     00013880
               MOVE 0.1680 TO WS-RATE                                   00013890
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
               MOVE 695 TO WS-MIN                                       00014010
               MOVE 43228 TO WS-MAX                                     00014020
               MOVE 0.1691 TO WS-RATE                                   00014030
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
               MOVE 702 TO WS-MIN                                       00014150
               MOVE 43272 TO WS-MAX                                     00014160
               MOVE 0.1702 TO WS-RATE                                   00014170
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
               MOVE 709 TO WS-MIN                                       00014290
               MOVE 43316 TO WS-MAX                                     00014300
               MOVE 0.1713 TO WS-RATE                                   00014310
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
               MOVE 716 TO WS-MIN                                       00014430
               MOVE 43360 TO WS-MAX                                     00014440
               MOVE 0.1724 TO WS-RATE                                   00014450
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
               MOVE 723 TO WS-MIN                                       00014570
               MOVE 43404 TO WS-MAX                                     00014580
               MOVE 0.1735 TO WS-RATE                                   00014590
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
               MOVE 730 TO WS-MIN                                       00014710
               MOVE 43448 TO WS-MAX                                     00014720
               MOVE 0.1746 TO WS-RATE                                   00014730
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
               MOVE 737 TO WS-MIN                                       00014850
               MOVE 43492 TO WS-MAX                                     00014860
               MOVE 0.1757 TO WS-RATE                                   00014870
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
               MOVE 744 TO WS-MIN                                       00014990
               MOVE 43536 TO WS-MAX                                     00015000
               MOVE 0.1768 TO WS-RATE                                   00015010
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
