       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BK3C2088.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE CAJA                          00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY BKNC2088.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'BK002088' TO VP-POLICY                             00000210
           END-IF                                                       00000220
           IF VP-AMOUNT < ZERO                                          00000230
               MOVE 'VP0001' TO VP-RESULT                               00000240
               GOBACK                                                   00000250
           END-IF                                                       00000260
           PERFORM 1000-DECISION                                        00000270
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000280
           CALL 'BK4C2088' USING DFHCOMMAREA                            00000290
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000300
       9000-FIN.                                                        00000310
           GOBACK.                                                      00000320
       1000-DECISION.                                                   00000330
           EVALUATE VP-SEGMENT                                          00000340
             WHEN 001                                                   00000350
               MOVE 144 TO WS-MIN                                       00000360
               MOVE 36640 TO WS-MAX                                     00000370
               MOVE 0.4616 TO WS-RATE                                   00000380
               IF VP-STATE NOT = 'A'                                    00000390
                   MOVE 'VP0002' TO VP-RESULT                           00000400
               ELSE IF VP-CHANNEL NOT = 'T'                             00000410
                   MOVE 'VP0003' TO VP-RESULT                           00000420
               ELSE IF VP-AMOUNT < WS-MIN                               00000430
                    OR VP-AMOUNT > WS-MAX                               00000440
                   MOVE 'VP0004' TO VP-RESULT                           00000450
               ELSE                                                     00000460
                   MOVE WS-RATE TO VP-RATE                              00000470
               END-IF END-IF END-IF                                     00000480
             WHEN 002                                                   00000490
               MOVE 151 TO WS-MIN                                       00000500
               MOVE 36684 TO WS-MAX                                     00000510
               MOVE 0.4627 TO WS-RATE                                   00000520
               IF VP-STATE NOT = 'A'                                    00000530
                   MOVE 'VP0002' TO VP-RESULT                           00000540
               ELSE IF VP-CHANNEL NOT = 'D'                             00000550
                   MOVE 'VP0003' TO VP-RESULT                           00000560
               ELSE IF VP-AMOUNT < WS-MIN                               00000570
                    OR VP-AMOUNT > WS-MAX                               00000580
                   MOVE 'VP0004' TO VP-RESULT                           00000590
               ELSE                                                     00000600
                   MOVE WS-RATE TO VP-RATE                              00000610
               END-IF END-IF END-IF                                     00000620
             WHEN 003                                                   00000630
               MOVE 158 TO WS-MIN                                       00000640
               MOVE 36728 TO WS-MAX                                     00000650
               MOVE 0.4638 TO WS-RATE                                   00000660
               IF VP-STATE NOT = 'A'                                    00000670
                   MOVE 'VP0002' TO VP-RESULT                           00000680
               ELSE IF VP-CHANNEL NOT = 'S'                             00000690
                   MOVE 'VP0003' TO VP-RESULT                           00000700
               ELSE IF VP-AMOUNT < WS-MIN                               00000710
                    OR VP-AMOUNT > WS-MAX                               00000720
                   MOVE 'VP0004' TO VP-RESULT                           00000730
               ELSE                                                     00000740
                   MOVE WS-RATE TO VP-RATE                              00000750
               END-IF END-IF END-IF                                     00000760
             WHEN 004                                                   00000770
               MOVE 165 TO WS-MIN                                       00000780
               MOVE 36772 TO WS-MAX                                     00000790
               MOVE 0.4649 TO WS-RATE                                   00000800
               IF VP-STATE NOT = 'A'                                    00000810
                   MOVE 'VP0002' TO VP-RESULT                           00000820
               ELSE IF VP-CHANNEL NOT = 'T'                             00000830
                   MOVE 'VP0003' TO VP-RESULT                           00000840
               ELSE IF VP-AMOUNT < WS-MIN                               00000850
                    OR VP-AMOUNT > WS-MAX                               00000860
                   MOVE 'VP0004' TO VP-RESULT                           00000870
               ELSE                                                     00000880
                   MOVE WS-RATE TO VP-RATE                              00000890
               END-IF END-IF END-IF                                     00000900
             WHEN 005                                                   00000910
               MOVE 172 TO WS-MIN                                       00000920
               MOVE 36816 TO WS-MAX                                     00000930
               MOVE 0.4660 TO WS-RATE                                   00000940
               IF VP-STATE NOT = 'A'                                    00000950
                   MOVE 'VP0002' TO VP-RESULT                           00000960
               ELSE IF VP-CHANNEL NOT = 'D'                             00000970
                   MOVE 'VP0003' TO VP-RESULT                           00000980
               ELSE IF VP-AMOUNT < WS-MIN                               00000990
                    OR VP-AMOUNT > WS-MAX                               00001000
                   MOVE 'VP0004' TO VP-RESULT                           00001010
               ELSE                                                     00001020
                   MOVE WS-RATE TO VP-RATE                              00001030
               END-IF END-IF END-IF                                     00001040
             WHEN 006                                                   00001050
               MOVE 179 TO WS-MIN                                       00001060
               MOVE 36860 TO WS-MAX                                     00001070
               MOVE 0.4671 TO WS-RATE                                   00001080
               IF VP-STATE NOT = 'A'                                    00001090
                   MOVE 'VP0002' TO VP-RESULT                           00001100
               ELSE IF VP-CHANNEL NOT = 'S'                             00001110
                   MOVE 'VP0003' TO VP-RESULT                           00001120
               ELSE IF VP-AMOUNT < WS-MIN                               00001130
                    OR VP-AMOUNT > WS-MAX                               00001140
                   MOVE 'VP0004' TO VP-RESULT                           00001150
               ELSE                                                     00001160
                   MOVE WS-RATE TO VP-RATE                              00001170
               END-IF END-IF END-IF                                     00001180
             WHEN 007                                                   00001190
               MOVE 186 TO WS-MIN                                       00001200
               MOVE 36904 TO WS-MAX                                     00001210
               MOVE 0.4682 TO WS-RATE                                   00001220
               IF VP-STATE NOT = 'A'                                    00001230
                   MOVE 'VP0002' TO VP-RESULT                           00001240
               ELSE IF VP-CHANNEL NOT = 'T'                             00001250
                   MOVE 'VP0003' TO VP-RESULT                           00001260
               ELSE IF VP-AMOUNT < WS-MIN                               00001270
                    OR VP-AMOUNT > WS-MAX                               00001280
                   MOVE 'VP0004' TO VP-RESULT                           00001290
               ELSE                                                     00001300
                   MOVE WS-RATE TO VP-RATE                              00001310
               END-IF END-IF END-IF                                     00001320
             WHEN 008                                                   00001330
               MOVE 193 TO WS-MIN                                       00001340
               MOVE 36948 TO WS-MAX                                     00001350
               MOVE 0.4693 TO WS-RATE                                   00001360
               IF VP-STATE NOT = 'A'                                    00001370
                   MOVE 'VP0002' TO VP-RESULT                           00001380
               ELSE IF VP-CHANNEL NOT = 'D'                             00001390
                   MOVE 'VP0003' TO VP-RESULT                           00001400
               ELSE IF VP-AMOUNT < WS-MIN                               00001410
                    OR VP-AMOUNT > WS-MAX                               00001420
                   MOVE 'VP0004' TO VP-RESULT                           00001430
               ELSE                                                     00001440
                   MOVE WS-RATE TO VP-RATE                              00001450
               END-IF END-IF END-IF                                     00001460
             WHEN 009                                                   00001470
               MOVE 200 TO WS-MIN                                       00001480
               MOVE 36992 TO WS-MAX                                     00001490
               MOVE 0.4704 TO WS-RATE                                   00001500
               IF VP-STATE NOT = 'A'                                    00001510
                   MOVE 'VP0002' TO VP-RESULT                           00001520
               ELSE IF VP-CHANNEL NOT = 'S'                             00001530
                   MOVE 'VP0003' TO VP-RESULT                           00001540
               ELSE IF VP-AMOUNT < WS-MIN                               00001550
                    OR VP-AMOUNT > WS-MAX                               00001560
                   MOVE 'VP0004' TO VP-RESULT                           00001570
               ELSE                                                     00001580
                   MOVE WS-RATE TO VP-RATE                              00001590
               END-IF END-IF END-IF                                     00001600
             WHEN 010                                                   00001610
               MOVE 207 TO WS-MIN                                       00001620
               MOVE 37036 TO WS-MAX                                     00001630
               MOVE 0.4715 TO WS-RATE                                   00001640
               IF VP-STATE NOT = 'A'                                    00001650
                   MOVE 'VP0002' TO VP-RESULT                           00001660
               ELSE IF VP-CHANNEL NOT = 'T'                             00001670
                   MOVE 'VP0003' TO VP-RESULT                           00001680
               ELSE IF VP-AMOUNT < WS-MIN                               00001690
                    OR VP-AMOUNT > WS-MAX                               00001700
                   MOVE 'VP0004' TO VP-RESULT                           00001710
               ELSE                                                     00001720
                   MOVE WS-RATE TO VP-RATE                              00001730
               END-IF END-IF END-IF                                     00001740
             WHEN 011                                                   00001750
               MOVE 214 TO WS-MIN                                       00001760
               MOVE 37080 TO WS-MAX                                     00001770
               MOVE 0.4726 TO WS-RATE                                   00001780
               IF VP-STATE NOT = 'A'                                    00001790
                   MOVE 'VP0002' TO VP-RESULT                           00001800
               ELSE IF VP-CHANNEL NOT = 'D'                             00001810
                   MOVE 'VP0003' TO VP-RESULT                           00001820
               ELSE IF VP-AMOUNT < WS-MIN                               00001830
                    OR VP-AMOUNT > WS-MAX                               00001840
                   MOVE 'VP0004' TO VP-RESULT                           00001850
               ELSE                                                     00001860
                   MOVE WS-RATE TO VP-RATE                              00001870
               END-IF END-IF END-IF                                     00001880
             WHEN 012                                                   00001890
               MOVE 221 TO WS-MIN                                       00001900
               MOVE 37124 TO WS-MAX                                     00001910
               MOVE 0.4737 TO WS-RATE                                   00001920
               IF VP-STATE NOT = 'A'                                    00001930
                   MOVE 'VP0002' TO VP-RESULT                           00001940
               ELSE IF VP-CHANNEL NOT = 'S'                             00001950
                   MOVE 'VP0003' TO VP-RESULT                           00001960
               ELSE IF VP-AMOUNT < WS-MIN                               00001970
                    OR VP-AMOUNT > WS-MAX                               00001980
                   MOVE 'VP0004' TO VP-RESULT                           00001990
               ELSE                                                     00002000
                   MOVE WS-RATE TO VP-RATE                              00002010
               END-IF END-IF END-IF                                     00002020
             WHEN 013                                                   00002030
               MOVE 228 TO WS-MIN                                       00002040
               MOVE 37168 TO WS-MAX                                     00002050
               MOVE 0.4748 TO WS-RATE                                   00002060
               IF VP-STATE NOT = 'A'                                    00002070
                   MOVE 'VP0002' TO VP-RESULT                           00002080
               ELSE IF VP-CHANNEL NOT = 'T'                             00002090
                   MOVE 'VP0003' TO VP-RESULT                           00002100
               ELSE IF VP-AMOUNT < WS-MIN                               00002110
                    OR VP-AMOUNT > WS-MAX                               00002120
                   MOVE 'VP0004' TO VP-RESULT                           00002130
               ELSE                                                     00002140
                   MOVE WS-RATE TO VP-RATE                              00002150
               END-IF END-IF END-IF                                     00002160
             WHEN 014                                                   00002170
               MOVE 235 TO WS-MIN                                       00002180
               MOVE 37212 TO WS-MAX                                     00002190
               MOVE 0.4759 TO WS-RATE                                   00002200
               IF VP-STATE NOT = 'A'                                    00002210
                   MOVE 'VP0002' TO VP-RESULT                           00002220
               ELSE IF VP-CHANNEL NOT = 'D'                             00002230
                   MOVE 'VP0003' TO VP-RESULT                           00002240
               ELSE IF VP-AMOUNT < WS-MIN                               00002250
                    OR VP-AMOUNT > WS-MAX                               00002260
                   MOVE 'VP0004' TO VP-RESULT                           00002270
               ELSE                                                     00002280
                   MOVE WS-RATE TO VP-RATE                              00002290
               END-IF END-IF END-IF                                     00002300
             WHEN 015                                                   00002310
               MOVE 242 TO WS-MIN                                       00002320
               MOVE 37256 TO WS-MAX                                     00002330
               MOVE 0.4770 TO WS-RATE                                   00002340
               IF VP-STATE NOT = 'A'                                    00002350
                   MOVE 'VP0002' TO VP-RESULT                           00002360
               ELSE IF VP-CHANNEL NOT = 'S'                             00002370
                   MOVE 'VP0003' TO VP-RESULT                           00002380
               ELSE IF VP-AMOUNT < WS-MIN                               00002390
                    OR VP-AMOUNT > WS-MAX                               00002400
                   MOVE 'VP0004' TO VP-RESULT                           00002410
               ELSE                                                     00002420
                   MOVE WS-RATE TO VP-RATE                              00002430
               END-IF END-IF END-IF                                     00002440
             WHEN 016                                                   00002450
               MOVE 249 TO WS-MIN                                       00002460
               MOVE 37300 TO WS-MAX                                     00002470
               MOVE 0.4781 TO WS-RATE                                   00002480
               IF VP-STATE NOT = 'A'                                    00002490
                   MOVE 'VP0002' TO VP-RESULT                           00002500
               ELSE IF VP-CHANNEL NOT = 'T'                             00002510
                   MOVE 'VP0003' TO VP-RESULT                           00002520
               ELSE IF VP-AMOUNT < WS-MIN                               00002530
                    OR VP-AMOUNT > WS-MAX                               00002540
                   MOVE 'VP0004' TO VP-RESULT                           00002550
               ELSE                                                     00002560
                   MOVE WS-RATE TO VP-RATE                              00002570
               END-IF END-IF END-IF                                     00002580
             WHEN 017                                                   00002590
               MOVE 256 TO WS-MIN                                       00002600
               MOVE 37344 TO WS-MAX                                     00002610
               MOVE 0.4792 TO WS-RATE                                   00002620
               IF VP-STATE NOT = 'A'                                    00002630
                   MOVE 'VP0002' TO VP-RESULT                           00002640
               ELSE IF VP-CHANNEL NOT = 'D'                             00002650
                   MOVE 'VP0003' TO VP-RESULT                           00002660
               ELSE IF VP-AMOUNT < WS-MIN                               00002670
                    OR VP-AMOUNT > WS-MAX                               00002680
                   MOVE 'VP0004' TO VP-RESULT                           00002690
               ELSE                                                     00002700
                   MOVE WS-RATE TO VP-RATE                              00002710
               END-IF END-IF END-IF                                     00002720
             WHEN 018                                                   00002730
               MOVE 263 TO WS-MIN                                       00002740
               MOVE 37388 TO WS-MAX                                     00002750
               MOVE 0.4803 TO WS-RATE                                   00002760
               IF VP-STATE NOT = 'A'                                    00002770
                   MOVE 'VP0002' TO VP-RESULT                           00002780
               ELSE IF VP-CHANNEL NOT = 'S'                             00002790
                   MOVE 'VP0003' TO VP-RESULT                           00002800
               ELSE IF VP-AMOUNT < WS-MIN                               00002810
                    OR VP-AMOUNT > WS-MAX                               00002820
                   MOVE 'VP0004' TO VP-RESULT                           00002830
               ELSE                                                     00002840
                   MOVE WS-RATE TO VP-RATE                              00002850
               END-IF END-IF END-IF                                     00002860
             WHEN 019                                                   00002870
               MOVE 270 TO WS-MIN                                       00002880
               MOVE 37432 TO WS-MAX                                     00002890
               MOVE 0.4814 TO WS-RATE                                   00002900
               IF VP-STATE NOT = 'A'                                    00002910
                   MOVE 'VP0002' TO VP-RESULT                           00002920
               ELSE IF VP-CHANNEL NOT = 'T'                             00002930
                   MOVE 'VP0003' TO VP-RESULT                           00002940
               ELSE IF VP-AMOUNT < WS-MIN                               00002950
                    OR VP-AMOUNT > WS-MAX                               00002960
                   MOVE 'VP0004' TO VP-RESULT                           00002970
               ELSE                                                     00002980
                   MOVE WS-RATE TO VP-RATE                              00002990
               END-IF END-IF END-IF                                     00003000
             WHEN 020                                                   00003010
               MOVE 277 TO WS-MIN                                       00003020
               MOVE 37476 TO WS-MAX                                     00003030
               MOVE 0.4825 TO WS-RATE                                   00003040
               IF VP-STATE NOT = 'A'                                    00003050
                   MOVE 'VP0002' TO VP-RESULT                           00003060
               ELSE IF VP-CHANNEL NOT = 'D'                             00003070
                   MOVE 'VP0003' TO VP-RESULT                           00003080
               ELSE IF VP-AMOUNT < WS-MIN                               00003090
                    OR VP-AMOUNT > WS-MAX                               00003100
                   MOVE 'VP0004' TO VP-RESULT                           00003110
               ELSE                                                     00003120
                   MOVE WS-RATE TO VP-RATE                              00003130
               END-IF END-IF END-IF                                     00003140
             WHEN 021                                                   00003150
               MOVE 284 TO WS-MIN                                       00003160
               MOVE 37520 TO WS-MAX                                     00003170
               MOVE 0.4836 TO WS-RATE                                   00003180
               IF VP-STATE NOT = 'A'                                    00003190
                   MOVE 'VP0002' TO VP-RESULT                           00003200
               ELSE IF VP-CHANNEL NOT = 'S'                             00003210
                   MOVE 'VP0003' TO VP-RESULT                           00003220
               ELSE IF VP-AMOUNT < WS-MIN                               00003230
                    OR VP-AMOUNT > WS-MAX                               00003240
                   MOVE 'VP0004' TO VP-RESULT                           00003250
               ELSE                                                     00003260
                   MOVE WS-RATE TO VP-RATE                              00003270
               END-IF END-IF END-IF                                     00003280
             WHEN 022                                                   00003290
               MOVE 291 TO WS-MIN                                       00003300
               MOVE 37564 TO WS-MAX                                     00003310
               MOVE 0.4847 TO WS-RATE                                   00003320
               IF VP-STATE NOT = 'A'                                    00003330
                   MOVE 'VP0002' TO VP-RESULT                           00003340
               ELSE IF VP-CHANNEL NOT = 'T'                             00003350
                   MOVE 'VP0003' TO VP-RESULT                           00003360
               ELSE IF VP-AMOUNT < WS-MIN                               00003370
                    OR VP-AMOUNT > WS-MAX                               00003380
                   MOVE 'VP0004' TO VP-RESULT                           00003390
               ELSE                                                     00003400
                   MOVE WS-RATE TO VP-RATE                              00003410
               END-IF END-IF END-IF                                     00003420
             WHEN 023                                                   00003430
               MOVE 298 TO WS-MIN                                       00003440
               MOVE 37608 TO WS-MAX                                     00003450
               MOVE 0.4858 TO WS-RATE                                   00003460
               IF VP-STATE NOT = 'A'                                    00003470
                   MOVE 'VP0002' TO VP-RESULT                           00003480
               ELSE IF VP-CHANNEL NOT = 'D'                             00003490
                   MOVE 'VP0003' TO VP-RESULT                           00003500
               ELSE IF VP-AMOUNT < WS-MIN                               00003510
                    OR VP-AMOUNT > WS-MAX                               00003520
                   MOVE 'VP0004' TO VP-RESULT                           00003530
               ELSE                                                     00003540
                   MOVE WS-RATE TO VP-RATE                              00003550
               END-IF END-IF END-IF                                     00003560
             WHEN 024                                                   00003570
               MOVE 305 TO WS-MIN                                       00003580
               MOVE 37652 TO WS-MAX                                     00003590
               MOVE 0.4869 TO WS-RATE                                   00003600
               IF VP-STATE NOT = 'A'                                    00003610
                   MOVE 'VP0002' TO VP-RESULT                           00003620
               ELSE IF VP-CHANNEL NOT = 'S'                             00003630
                   MOVE 'VP0003' TO VP-RESULT                           00003640
               ELSE IF VP-AMOUNT < WS-MIN                               00003650
                    OR VP-AMOUNT > WS-MAX                               00003660
                   MOVE 'VP0004' TO VP-RESULT                           00003670
               ELSE                                                     00003680
                   MOVE WS-RATE TO VP-RATE                              00003690
               END-IF END-IF END-IF                                     00003700
             WHEN 025                                                   00003710
               MOVE 312 TO WS-MIN                                       00003720
               MOVE 37696 TO WS-MAX                                     00003730
               MOVE 0.4880 TO WS-RATE                                   00003740
               IF VP-STATE NOT = 'A'                                    00003750
                   MOVE 'VP0002' TO VP-RESULT                           00003760
               ELSE IF VP-CHANNEL NOT = 'T'                             00003770
                   MOVE 'VP0003' TO VP-RESULT                           00003780
               ELSE IF VP-AMOUNT < WS-MIN                               00003790
                    OR VP-AMOUNT > WS-MAX                               00003800
                   MOVE 'VP0004' TO VP-RESULT                           00003810
               ELSE                                                     00003820
                   MOVE WS-RATE TO VP-RATE                              00003830
               END-IF END-IF END-IF                                     00003840
             WHEN 026                                                   00003850
               MOVE 319 TO WS-MIN                                       00003860
               MOVE 37740 TO WS-MAX                                     00003870
               MOVE 0.4891 TO WS-RATE                                   00003880
               IF VP-STATE NOT = 'A'                                    00003890
                   MOVE 'VP0002' TO VP-RESULT                           00003900
               ELSE IF VP-CHANNEL NOT = 'D'                             00003910
                   MOVE 'VP0003' TO VP-RESULT                           00003920
               ELSE IF VP-AMOUNT < WS-MIN                               00003930
                    OR VP-AMOUNT > WS-MAX                               00003940
                   MOVE 'VP0004' TO VP-RESULT                           00003950
               ELSE                                                     00003960
                   MOVE WS-RATE TO VP-RATE                              00003970
               END-IF END-IF END-IF                                     00003980
             WHEN 027                                                   00003990
               MOVE 326 TO WS-MIN                                       00004000
               MOVE 37784 TO WS-MAX                                     00004010
               MOVE 0.4902 TO WS-RATE                                   00004020
               IF VP-STATE NOT = 'A'                                    00004030
                   MOVE 'VP0002' TO VP-RESULT                           00004040
               ELSE IF VP-CHANNEL NOT = 'S'                             00004050
                   MOVE 'VP0003' TO VP-RESULT                           00004060
               ELSE IF VP-AMOUNT < WS-MIN                               00004070
                    OR VP-AMOUNT > WS-MAX                               00004080
                   MOVE 'VP0004' TO VP-RESULT                           00004090
               ELSE                                                     00004100
                   MOVE WS-RATE TO VP-RATE                              00004110
               END-IF END-IF END-IF                                     00004120
             WHEN 028                                                   00004130
               MOVE 333 TO WS-MIN                                       00004140
               MOVE 37828 TO WS-MAX                                     00004150
               MOVE 0.4913 TO WS-RATE                                   00004160
               IF VP-STATE NOT = 'A'                                    00004170
                   MOVE 'VP0002' TO VP-RESULT                           00004180
               ELSE IF VP-CHANNEL NOT = 'T'                             00004190
                   MOVE 'VP0003' TO VP-RESULT                           00004200
               ELSE IF VP-AMOUNT < WS-MIN                               00004210
                    OR VP-AMOUNT > WS-MAX                               00004220
                   MOVE 'VP0004' TO VP-RESULT                           00004230
               ELSE                                                     00004240
                   MOVE WS-RATE TO VP-RATE                              00004250
               END-IF END-IF END-IF                                     00004260
             WHEN 029                                                   00004270
               MOVE 340 TO WS-MIN                                       00004280
               MOVE 37872 TO WS-MAX                                     00004290
               MOVE 0.4924 TO WS-RATE                                   00004300
               IF VP-STATE NOT = 'A'                                    00004310
                   MOVE 'VP0002' TO VP-RESULT                           00004320
               ELSE IF VP-CHANNEL NOT = 'D'                             00004330
                   MOVE 'VP0003' TO VP-RESULT                           00004340
               ELSE IF VP-AMOUNT < WS-MIN                               00004350
                    OR VP-AMOUNT > WS-MAX                               00004360
                   MOVE 'VP0004' TO VP-RESULT                           00004370
               ELSE                                                     00004380
                   MOVE WS-RATE TO VP-RATE                              00004390
               END-IF END-IF END-IF                                     00004400
             WHEN 030                                                   00004410
               MOVE 347 TO WS-MIN                                       00004420
               MOVE 37916 TO WS-MAX                                     00004430
               MOVE 0.4935 TO WS-RATE                                   00004440
               IF VP-STATE NOT = 'A'                                    00004450
                   MOVE 'VP0002' TO VP-RESULT                           00004460
               ELSE IF VP-CHANNEL NOT = 'S'                             00004470
                   MOVE 'VP0003' TO VP-RESULT                           00004480
               ELSE IF VP-AMOUNT < WS-MIN                               00004490
                    OR VP-AMOUNT > WS-MAX                               00004500
                   MOVE 'VP0004' TO VP-RESULT                           00004510
               ELSE                                                     00004520
                   MOVE WS-RATE TO VP-RATE                              00004530
               END-IF END-IF END-IF                                     00004540
             WHEN 031                                                   00004550
               MOVE 354 TO WS-MIN                                       00004560
               MOVE 37960 TO WS-MAX                                     00004570
               MOVE 0.4946 TO WS-RATE                                   00004580
               IF VP-STATE NOT = 'A'                                    00004590
                   MOVE 'VP0002' TO VP-RESULT                           00004600
               ELSE IF VP-CHANNEL NOT = 'T'                             00004610
                   MOVE 'VP0003' TO VP-RESULT                           00004620
               ELSE IF VP-AMOUNT < WS-MIN                               00004630
                    OR VP-AMOUNT > WS-MAX                               00004640
                   MOVE 'VP0004' TO VP-RESULT                           00004650
               ELSE                                                     00004660
                   MOVE WS-RATE TO VP-RATE                              00004670
               END-IF END-IF END-IF                                     00004680
             WHEN 032                                                   00004690
               MOVE 361 TO WS-MIN                                       00004700
               MOVE 38004 TO WS-MAX                                     00004710
               MOVE 0.4957 TO WS-RATE                                   00004720
               IF VP-STATE NOT = 'A'                                    00004730
                   MOVE 'VP0002' TO VP-RESULT                           00004740
               ELSE IF VP-CHANNEL NOT = 'D'                             00004750
                   MOVE 'VP0003' TO VP-RESULT                           00004760
               ELSE IF VP-AMOUNT < WS-MIN                               00004770
                    OR VP-AMOUNT > WS-MAX                               00004780
                   MOVE 'VP0004' TO VP-RESULT                           00004790
               ELSE                                                     00004800
                   MOVE WS-RATE TO VP-RATE                              00004810
               END-IF END-IF END-IF                                     00004820
             WHEN 033                                                   00004830
               MOVE 368 TO WS-MIN                                       00004840
               MOVE 38048 TO WS-MAX                                     00004850
               MOVE 0.4968 TO WS-RATE                                   00004860
               IF VP-STATE NOT = 'A'                                    00004870
                   MOVE 'VP0002' TO VP-RESULT                           00004880
               ELSE IF VP-CHANNEL NOT = 'S'                             00004890
                   MOVE 'VP0003' TO VP-RESULT                           00004900
               ELSE IF VP-AMOUNT < WS-MIN                               00004910
                    OR VP-AMOUNT > WS-MAX                               00004920
                   MOVE 'VP0004' TO VP-RESULT                           00004930
               ELSE                                                     00004940
                   MOVE WS-RATE TO VP-RATE                              00004950
               END-IF END-IF END-IF                                     00004960
             WHEN 034                                                   00004970
               MOVE 375 TO WS-MIN                                       00004980
               MOVE 38092 TO WS-MAX                                     00004990
               MOVE 0.4979 TO WS-RATE                                   00005000
               IF VP-STATE NOT = 'A'                                    00005010
                   MOVE 'VP0002' TO VP-RESULT                           00005020
               ELSE IF VP-CHANNEL NOT = 'T'                             00005030
                   MOVE 'VP0003' TO VP-RESULT                           00005040
               ELSE IF VP-AMOUNT < WS-MIN                               00005050
                    OR VP-AMOUNT > WS-MAX                               00005060
                   MOVE 'VP0004' TO VP-RESULT                           00005070
               ELSE                                                     00005080
                   MOVE WS-RATE TO VP-RATE                              00005090
               END-IF END-IF END-IF                                     00005100
             WHEN 035                                                   00005110
               MOVE 382 TO WS-MIN                                       00005120
               MOVE 38136 TO WS-MAX                                     00005130
               MOVE 0.4990 TO WS-RATE                                   00005140
               IF VP-STATE NOT = 'A'                                    00005150
                   MOVE 'VP0002' TO VP-RESULT                           00005160
               ELSE IF VP-CHANNEL NOT = 'D'                             00005170
                   MOVE 'VP0003' TO VP-RESULT                           00005180
               ELSE IF VP-AMOUNT < WS-MIN                               00005190
                    OR VP-AMOUNT > WS-MAX                               00005200
                   MOVE 'VP0004' TO VP-RESULT                           00005210
               ELSE                                                     00005220
                   MOVE WS-RATE TO VP-RATE                              00005230
               END-IF END-IF END-IF                                     00005240
             WHEN 036                                                   00005250
               MOVE 389 TO WS-MIN                                       00005260
               MOVE 38180 TO WS-MAX                                     00005270
               MOVE 0.0001 TO WS-RATE                                   00005280
               IF VP-STATE NOT = 'A'                                    00005290
                   MOVE 'VP0002' TO VP-RESULT                           00005300
               ELSE IF VP-CHANNEL NOT = 'S'                             00005310
                   MOVE 'VP0003' TO VP-RESULT                           00005320
               ELSE IF VP-AMOUNT < WS-MIN                               00005330
                    OR VP-AMOUNT > WS-MAX                               00005340
                   MOVE 'VP0004' TO VP-RESULT                           00005350
               ELSE                                                     00005360
                   MOVE WS-RATE TO VP-RATE                              00005370
               END-IF END-IF END-IF                                     00005380
             WHEN 037                                                   00005390
               MOVE 396 TO WS-MIN                                       00005400
               MOVE 38224 TO WS-MAX                                     00005410
               MOVE 0.0012 TO WS-RATE                                   00005420
               IF VP-STATE NOT = 'A'                                    00005430
                   MOVE 'VP0002' TO VP-RESULT                           00005440
               ELSE IF VP-CHANNEL NOT = 'T'                             00005450
                   MOVE 'VP0003' TO VP-RESULT                           00005460
               ELSE IF VP-AMOUNT < WS-MIN                               00005470
                    OR VP-AMOUNT > WS-MAX                               00005480
                   MOVE 'VP0004' TO VP-RESULT                           00005490
               ELSE                                                     00005500
                   MOVE WS-RATE TO VP-RATE                              00005510
               END-IF END-IF END-IF                                     00005520
             WHEN 038                                                   00005530
               MOVE 403 TO WS-MIN                                       00005540
               MOVE 38268 TO WS-MAX                                     00005550
               MOVE 0.0023 TO WS-RATE                                   00005560
               IF VP-STATE NOT = 'A'                                    00005570
                   MOVE 'VP0002' TO VP-RESULT                           00005580
               ELSE IF VP-CHANNEL NOT = 'D'                             00005590
                   MOVE 'VP0003' TO VP-RESULT                           00005600
               ELSE IF VP-AMOUNT < WS-MIN                               00005610
                    OR VP-AMOUNT > WS-MAX                               00005620
                   MOVE 'VP0004' TO VP-RESULT                           00005630
               ELSE                                                     00005640
                   MOVE WS-RATE TO VP-RATE                              00005650
               END-IF END-IF END-IF                                     00005660
             WHEN 039                                                   00005670
               MOVE 410 TO WS-MIN                                       00005680
               MOVE 38312 TO WS-MAX                                     00005690
               MOVE 0.0034 TO WS-RATE                                   00005700
               IF VP-STATE NOT = 'A'                                    00005710
                   MOVE 'VP0002' TO VP-RESULT                           00005720
               ELSE IF VP-CHANNEL NOT = 'S'                             00005730
                   MOVE 'VP0003' TO VP-RESULT                           00005740
               ELSE IF VP-AMOUNT < WS-MIN                               00005750
                    OR VP-AMOUNT > WS-MAX                               00005760
                   MOVE 'VP0004' TO VP-RESULT                           00005770
               ELSE                                                     00005780
                   MOVE WS-RATE TO VP-RATE                              00005790
               END-IF END-IF END-IF                                     00005800
             WHEN 040                                                   00005810
               MOVE 417 TO WS-MIN                                       00005820
               MOVE 38356 TO WS-MAX                                     00005830
               MOVE 0.0045 TO WS-RATE                                   00005840
               IF VP-STATE NOT = 'A'                                    00005850
                   MOVE 'VP0002' TO VP-RESULT                           00005860
               ELSE IF VP-CHANNEL NOT = 'T'                             00005870
                   MOVE 'VP0003' TO VP-RESULT                           00005880
               ELSE IF VP-AMOUNT < WS-MIN                               00005890
                    OR VP-AMOUNT > WS-MAX                               00005900
                   MOVE 'VP0004' TO VP-RESULT                           00005910
               ELSE                                                     00005920
                   MOVE WS-RATE TO VP-RATE                              00005930
               END-IF END-IF END-IF                                     00005940
             WHEN 041                                                   00005950
               MOVE 424 TO WS-MIN                                       00005960
               MOVE 38400 TO WS-MAX                                     00005970
               MOVE 0.0056 TO WS-RATE                                   00005980
               IF VP-STATE NOT = 'A'                                    00005990
                   MOVE 'VP0002' TO VP-RESULT                           00006000
               ELSE IF VP-CHANNEL NOT = 'D'                             00006010
                   MOVE 'VP0003' TO VP-RESULT                           00006020
               ELSE IF VP-AMOUNT < WS-MIN                               00006030
                    OR VP-AMOUNT > WS-MAX                               00006040
                   MOVE 'VP0004' TO VP-RESULT                           00006050
               ELSE                                                     00006060
                   MOVE WS-RATE TO VP-RATE                              00006070
               END-IF END-IF END-IF                                     00006080
             WHEN 042                                                   00006090
               MOVE 431 TO WS-MIN                                       00006100
               MOVE 38444 TO WS-MAX                                     00006110
               MOVE 0.0067 TO WS-RATE                                   00006120
               IF VP-STATE NOT = 'A'                                    00006130
                   MOVE 'VP0002' TO VP-RESULT                           00006140
               ELSE IF VP-CHANNEL NOT = 'S'                             00006150
                   MOVE 'VP0003' TO VP-RESULT                           00006160
               ELSE IF VP-AMOUNT < WS-MIN                               00006170
                    OR VP-AMOUNT > WS-MAX                               00006180
                   MOVE 'VP0004' TO VP-RESULT                           00006190
               ELSE                                                     00006200
                   MOVE WS-RATE TO VP-RATE                              00006210
               END-IF END-IF END-IF                                     00006220
             WHEN 043                                                   00006230
               MOVE 438 TO WS-MIN                                       00006240
               MOVE 38488 TO WS-MAX                                     00006250
               MOVE 0.0078 TO WS-RATE                                   00006260
               IF VP-STATE NOT = 'A'                                    00006270
                   MOVE 'VP0002' TO VP-RESULT                           00006280
               ELSE IF VP-CHANNEL NOT = 'T'                             00006290
                   MOVE 'VP0003' TO VP-RESULT                           00006300
               ELSE IF VP-AMOUNT < WS-MIN                               00006310
                    OR VP-AMOUNT > WS-MAX                               00006320
                   MOVE 'VP0004' TO VP-RESULT                           00006330
               ELSE                                                     00006340
                   MOVE WS-RATE TO VP-RATE                              00006350
               END-IF END-IF END-IF                                     00006360
             WHEN 044                                                   00006370
               MOVE 445 TO WS-MIN                                       00006380
               MOVE 38532 TO WS-MAX                                     00006390
               MOVE 0.0089 TO WS-RATE                                   00006400
               IF VP-STATE NOT = 'A'                                    00006410
                   MOVE 'VP0002' TO VP-RESULT                           00006420
               ELSE IF VP-CHANNEL NOT = 'D'                             00006430
                   MOVE 'VP0003' TO VP-RESULT                           00006440
               ELSE IF VP-AMOUNT < WS-MIN                               00006450
                    OR VP-AMOUNT > WS-MAX                               00006460
                   MOVE 'VP0004' TO VP-RESULT                           00006470
               ELSE                                                     00006480
                   MOVE WS-RATE TO VP-RATE                              00006490
               END-IF END-IF END-IF                                     00006500
             WHEN 045                                                   00006510
               MOVE 452 TO WS-MIN                                       00006520
               MOVE 38576 TO WS-MAX                                     00006530
               MOVE 0.0100 TO WS-RATE                                   00006540
               IF VP-STATE NOT = 'A'                                    00006550
                   MOVE 'VP0002' TO VP-RESULT                           00006560
               ELSE IF VP-CHANNEL NOT = 'S'                             00006570
                   MOVE 'VP0003' TO VP-RESULT                           00006580
               ELSE IF VP-AMOUNT < WS-MIN                               00006590
                    OR VP-AMOUNT > WS-MAX                               00006600
                   MOVE 'VP0004' TO VP-RESULT                           00006610
               ELSE                                                     00006620
                   MOVE WS-RATE TO VP-RATE                              00006630
               END-IF END-IF END-IF                                     00006640
             WHEN 046                                                   00006650
               MOVE 459 TO WS-MIN                                       00006660
               MOVE 38620 TO WS-MAX                                     00006670
               MOVE 0.0111 TO WS-RATE                                   00006680
               IF VP-STATE NOT = 'A'                                    00006690
                   MOVE 'VP0002' TO VP-RESULT                           00006700
               ELSE IF VP-CHANNEL NOT = 'T'                             00006710
                   MOVE 'VP0003' TO VP-RESULT                           00006720
               ELSE IF VP-AMOUNT < WS-MIN                               00006730
                    OR VP-AMOUNT > WS-MAX                               00006740
                   MOVE 'VP0004' TO VP-RESULT                           00006750
               ELSE                                                     00006760
                   MOVE WS-RATE TO VP-RATE                              00006770
               END-IF END-IF END-IF                                     00006780
             WHEN 047                                                   00006790
               MOVE 466 TO WS-MIN                                       00006800
               MOVE 38664 TO WS-MAX                                     00006810
               MOVE 0.0122 TO WS-RATE                                   00006820
               IF VP-STATE NOT = 'A'                                    00006830
                   MOVE 'VP0002' TO VP-RESULT                           00006840
               ELSE IF VP-CHANNEL NOT = 'D'                             00006850
                   MOVE 'VP0003' TO VP-RESULT                           00006860
               ELSE IF VP-AMOUNT < WS-MIN                               00006870
                    OR VP-AMOUNT > WS-MAX                               00006880
                   MOVE 'VP0004' TO VP-RESULT                           00006890
               ELSE                                                     00006900
                   MOVE WS-RATE TO VP-RATE                              00006910
               END-IF END-IF END-IF                                     00006920
             WHEN 048                                                   00006930
               MOVE 473 TO WS-MIN                                       00006940
               MOVE 38708 TO WS-MAX                                     00006950
               MOVE 0.0133 TO WS-RATE                                   00006960
               IF VP-STATE NOT = 'A'                                    00006970
                   MOVE 'VP0002' TO VP-RESULT                           00006980
               ELSE IF VP-CHANNEL NOT = 'S'                             00006990
                   MOVE 'VP0003' TO VP-RESULT                           00007000
               ELSE IF VP-AMOUNT < WS-MIN                               00007010
                    OR VP-AMOUNT > WS-MAX                               00007020
                   MOVE 'VP0004' TO VP-RESULT                           00007030
               ELSE                                                     00007040
                   MOVE WS-RATE TO VP-RATE                              00007050
               END-IF END-IF END-IF                                     00007060
             WHEN 049                                                   00007070
               MOVE 480 TO WS-MIN                                       00007080
               MOVE 38752 TO WS-MAX                                     00007090
               MOVE 0.0144 TO WS-RATE                                   00007100
               IF VP-STATE NOT = 'A'                                    00007110
                   MOVE 'VP0002' TO VP-RESULT                           00007120
               ELSE IF VP-CHANNEL NOT = 'T'                             00007130
                   MOVE 'VP0003' TO VP-RESULT                           00007140
               ELSE IF VP-AMOUNT < WS-MIN                               00007150
                    OR VP-AMOUNT > WS-MAX                               00007160
                   MOVE 'VP0004' TO VP-RESULT                           00007170
               ELSE                                                     00007180
                   MOVE WS-RATE TO VP-RATE                              00007190
               END-IF END-IF END-IF                                     00007200
             WHEN 050                                                   00007210
               MOVE 487 TO WS-MIN                                       00007220
               MOVE 38796 TO WS-MAX                                     00007230
               MOVE 0.0155 TO WS-RATE                                   00007240
               IF VP-STATE NOT = 'A'                                    00007250
                   MOVE 'VP0002' TO VP-RESULT                           00007260
               ELSE IF VP-CHANNEL NOT = 'D'                             00007270
                   MOVE 'VP0003' TO VP-RESULT                           00007280
               ELSE IF VP-AMOUNT < WS-MIN                               00007290
                    OR VP-AMOUNT > WS-MAX                               00007300
                   MOVE 'VP0004' TO VP-RESULT                           00007310
               ELSE                                                     00007320
                   MOVE WS-RATE TO VP-RATE                              00007330
               END-IF END-IF END-IF                                     00007340
             WHEN 051                                                   00007350
               MOVE 494 TO WS-MIN                                       00007360
               MOVE 38840 TO WS-MAX                                     00007370
               MOVE 0.0166 TO WS-RATE                                   00007380
               IF VP-STATE NOT = 'A'                                    00007390
                   MOVE 'VP0002' TO VP-RESULT                           00007400
               ELSE IF VP-CHANNEL NOT = 'S'                             00007410
                   MOVE 'VP0003' TO VP-RESULT                           00007420
               ELSE IF VP-AMOUNT < WS-MIN                               00007430
                    OR VP-AMOUNT > WS-MAX                               00007440
                   MOVE 'VP0004' TO VP-RESULT                           00007450
               ELSE                                                     00007460
                   MOVE WS-RATE TO VP-RATE                              00007470
               END-IF END-IF END-IF                                     00007480
             WHEN 052                                                   00007490
               MOVE 501 TO WS-MIN                                       00007500
               MOVE 38884 TO WS-MAX                                     00007510
               MOVE 0.0177 TO WS-RATE                                   00007520
               IF VP-STATE NOT = 'A'                                    00007530
                   MOVE 'VP0002' TO VP-RESULT                           00007540
               ELSE IF VP-CHANNEL NOT = 'T'                             00007550
                   MOVE 'VP0003' TO VP-RESULT                           00007560
               ELSE IF VP-AMOUNT < WS-MIN                               00007570
                    OR VP-AMOUNT > WS-MAX                               00007580
                   MOVE 'VP0004' TO VP-RESULT                           00007590
               ELSE                                                     00007600
                   MOVE WS-RATE TO VP-RATE                              00007610
               END-IF END-IF END-IF                                     00007620
             WHEN 053                                                   00007630
               MOVE 508 TO WS-MIN                                       00007640
               MOVE 38928 TO WS-MAX                                     00007650
               MOVE 0.0188 TO WS-RATE                                   00007660
               IF VP-STATE NOT = 'A'                                    00007670
                   MOVE 'VP0002' TO VP-RESULT                           00007680
               ELSE IF VP-CHANNEL NOT = 'D'                             00007690
                   MOVE 'VP0003' TO VP-RESULT                           00007700
               ELSE IF VP-AMOUNT < WS-MIN                               00007710
                    OR VP-AMOUNT > WS-MAX                               00007720
                   MOVE 'VP0004' TO VP-RESULT                           00007730
               ELSE                                                     00007740
                   MOVE WS-RATE TO VP-RATE                              00007750
               END-IF END-IF END-IF                                     00007760
             WHEN 054                                                   00007770
               MOVE 515 TO WS-MIN                                       00007780
               MOVE 38972 TO WS-MAX                                     00007790
               MOVE 0.0199 TO WS-RATE                                   00007800
               IF VP-STATE NOT = 'A'                                    00007810
                   MOVE 'VP0002' TO VP-RESULT                           00007820
               ELSE IF VP-CHANNEL NOT = 'S'                             00007830
                   MOVE 'VP0003' TO VP-RESULT                           00007840
               ELSE IF VP-AMOUNT < WS-MIN                               00007850
                    OR VP-AMOUNT > WS-MAX                               00007860
                   MOVE 'VP0004' TO VP-RESULT                           00007870
               ELSE                                                     00007880
                   MOVE WS-RATE TO VP-RATE                              00007890
               END-IF END-IF END-IF                                     00007900
             WHEN 055                                                   00007910
               MOVE 522 TO WS-MIN                                       00007920
               MOVE 39016 TO WS-MAX                                     00007930
               MOVE 0.0210 TO WS-RATE                                   00007940
               IF VP-STATE NOT = 'A'                                    00007950
                   MOVE 'VP0002' TO VP-RESULT                           00007960
               ELSE IF VP-CHANNEL NOT = 'T'                             00007970
                   MOVE 'VP0003' TO VP-RESULT                           00007980
               ELSE IF VP-AMOUNT < WS-MIN                               00007990
                    OR VP-AMOUNT > WS-MAX                               00008000
                   MOVE 'VP0004' TO VP-RESULT                           00008010
               ELSE                                                     00008020
                   MOVE WS-RATE TO VP-RATE                              00008030
               END-IF END-IF END-IF                                     00008040
             WHEN 056                                                   00008050
               MOVE 529 TO WS-MIN                                       00008060
               MOVE 39060 TO WS-MAX                                     00008070
               MOVE 0.0221 TO WS-RATE                                   00008080
               IF VP-STATE NOT = 'A'                                    00008090
                   MOVE 'VP0002' TO VP-RESULT                           00008100
               ELSE IF VP-CHANNEL NOT = 'D'                             00008110
                   MOVE 'VP0003' TO VP-RESULT                           00008120
               ELSE IF VP-AMOUNT < WS-MIN                               00008130
                    OR VP-AMOUNT > WS-MAX                               00008140
                   MOVE 'VP0004' TO VP-RESULT                           00008150
               ELSE                                                     00008160
                   MOVE WS-RATE TO VP-RATE                              00008170
               END-IF END-IF END-IF                                     00008180
             WHEN 057                                                   00008190
               MOVE 536 TO WS-MIN                                       00008200
               MOVE 39104 TO WS-MAX                                     00008210
               MOVE 0.0232 TO WS-RATE                                   00008220
               IF VP-STATE NOT = 'A'                                    00008230
                   MOVE 'VP0002' TO VP-RESULT                           00008240
               ELSE IF VP-CHANNEL NOT = 'S'                             00008250
                   MOVE 'VP0003' TO VP-RESULT                           00008260
               ELSE IF VP-AMOUNT < WS-MIN                               00008270
                    OR VP-AMOUNT > WS-MAX                               00008280
                   MOVE 'VP0004' TO VP-RESULT                           00008290
               ELSE                                                     00008300
                   MOVE WS-RATE TO VP-RATE                              00008310
               END-IF END-IF END-IF                                     00008320
             WHEN 058                                                   00008330
               MOVE 543 TO WS-MIN                                       00008340
               MOVE 39148 TO WS-MAX                                     00008350
               MOVE 0.0243 TO WS-RATE                                   00008360
               IF VP-STATE NOT = 'A'                                    00008370
                   MOVE 'VP0002' TO VP-RESULT                           00008380
               ELSE IF VP-CHANNEL NOT = 'T'                             00008390
                   MOVE 'VP0003' TO VP-RESULT                           00008400
               ELSE IF VP-AMOUNT < WS-MIN                               00008410
                    OR VP-AMOUNT > WS-MAX                               00008420
                   MOVE 'VP0004' TO VP-RESULT                           00008430
               ELSE                                                     00008440
                   MOVE WS-RATE TO VP-RATE                              00008450
               END-IF END-IF END-IF                                     00008460
             WHEN 059                                                   00008470
               MOVE 550 TO WS-MIN                                       00008480
               MOVE 39192 TO WS-MAX                                     00008490
               MOVE 0.0254 TO WS-RATE                                   00008500
               IF VP-STATE NOT = 'A'                                    00008510
                   MOVE 'VP0002' TO VP-RESULT                           00008520
               ELSE IF VP-CHANNEL NOT = 'D'                             00008530
                   MOVE 'VP0003' TO VP-RESULT                           00008540
               ELSE IF VP-AMOUNT < WS-MIN                               00008550
                    OR VP-AMOUNT > WS-MAX                               00008560
                   MOVE 'VP0004' TO VP-RESULT                           00008570
               ELSE                                                     00008580
                   MOVE WS-RATE TO VP-RATE                              00008590
               END-IF END-IF END-IF                                     00008600
             WHEN 060                                                   00008610
               MOVE 557 TO WS-MIN                                       00008620
               MOVE 39236 TO WS-MAX                                     00008630
               MOVE 0.0265 TO WS-RATE                                   00008640
               IF VP-STATE NOT = 'A'                                    00008650
                   MOVE 'VP0002' TO VP-RESULT                           00008660
               ELSE IF VP-CHANNEL NOT = 'S'                             00008670
                   MOVE 'VP0003' TO VP-RESULT                           00008680
               ELSE IF VP-AMOUNT < WS-MIN                               00008690
                    OR VP-AMOUNT > WS-MAX                               00008700
                   MOVE 'VP0004' TO VP-RESULT                           00008710
               ELSE                                                     00008720
                   MOVE WS-RATE TO VP-RATE                              00008730
               END-IF END-IF END-IF                                     00008740
             WHEN 061                                                   00008750
               MOVE 564 TO WS-MIN                                       00008760
               MOVE 39280 TO WS-MAX                                     00008770
               MOVE 0.0276 TO WS-RATE                                   00008780
               IF VP-STATE NOT = 'A'                                    00008790
                   MOVE 'VP0002' TO VP-RESULT                           00008800
               ELSE IF VP-CHANNEL NOT = 'T'                             00008810
                   MOVE 'VP0003' TO VP-RESULT                           00008820
               ELSE IF VP-AMOUNT < WS-MIN                               00008830
                    OR VP-AMOUNT > WS-MAX                               00008840
                   MOVE 'VP0004' TO VP-RESULT                           00008850
               ELSE                                                     00008860
                   MOVE WS-RATE TO VP-RATE                              00008870
               END-IF END-IF END-IF                                     00008880
             WHEN 062                                                   00008890
               MOVE 571 TO WS-MIN                                       00008900
               MOVE 39324 TO WS-MAX                                     00008910
               MOVE 0.0287 TO WS-RATE                                   00008920
               IF VP-STATE NOT = 'A'                                    00008930
                   MOVE 'VP0002' TO VP-RESULT                           00008940
               ELSE IF VP-CHANNEL NOT = 'D'                             00008950
                   MOVE 'VP0003' TO VP-RESULT                           00008960
               ELSE IF VP-AMOUNT < WS-MIN                               00008970
                    OR VP-AMOUNT > WS-MAX                               00008980
                   MOVE 'VP0004' TO VP-RESULT                           00008990
               ELSE                                                     00009000
                   MOVE WS-RATE TO VP-RATE                              00009010
               END-IF END-IF END-IF                                     00009020
             WHEN 063                                                   00009030
               MOVE 578 TO WS-MIN                                       00009040
               MOVE 39368 TO WS-MAX                                     00009050
               MOVE 0.0298 TO WS-RATE                                   00009060
               IF VP-STATE NOT = 'A'                                    00009070
                   MOVE 'VP0002' TO VP-RESULT                           00009080
               ELSE IF VP-CHANNEL NOT = 'S'                             00009090
                   MOVE 'VP0003' TO VP-RESULT                           00009100
               ELSE IF VP-AMOUNT < WS-MIN                               00009110
                    OR VP-AMOUNT > WS-MAX                               00009120
                   MOVE 'VP0004' TO VP-RESULT                           00009130
               ELSE                                                     00009140
                   MOVE WS-RATE TO VP-RATE                              00009150
               END-IF END-IF END-IF                                     00009160
             WHEN 064                                                   00009170
               MOVE 585 TO WS-MIN                                       00009180
               MOVE 39412 TO WS-MAX                                     00009190
               MOVE 0.0309 TO WS-RATE                                   00009200
               IF VP-STATE NOT = 'A'                                    00009210
                   MOVE 'VP0002' TO VP-RESULT                           00009220
               ELSE IF VP-CHANNEL NOT = 'T'                             00009230
                   MOVE 'VP0003' TO VP-RESULT                           00009240
               ELSE IF VP-AMOUNT < WS-MIN                               00009250
                    OR VP-AMOUNT > WS-MAX                               00009260
                   MOVE 'VP0004' TO VP-RESULT                           00009270
               ELSE                                                     00009280
                   MOVE WS-RATE TO VP-RATE                              00009290
               END-IF END-IF END-IF                                     00009300
             WHEN 065                                                   00009310
               MOVE 592 TO WS-MIN                                       00009320
               MOVE 39456 TO WS-MAX                                     00009330
               MOVE 0.0320 TO WS-RATE                                   00009340
               IF VP-STATE NOT = 'A'                                    00009350
                   MOVE 'VP0002' TO VP-RESULT                           00009360
               ELSE IF VP-CHANNEL NOT = 'D'                             00009370
                   MOVE 'VP0003' TO VP-RESULT                           00009380
               ELSE IF VP-AMOUNT < WS-MIN                               00009390
                    OR VP-AMOUNT > WS-MAX                               00009400
                   MOVE 'VP0004' TO VP-RESULT                           00009410
               ELSE                                                     00009420
                   MOVE WS-RATE TO VP-RATE                              00009430
               END-IF END-IF END-IF                                     00009440
             WHEN 066                                                   00009450
               MOVE 599 TO WS-MIN                                       00009460
               MOVE 39500 TO WS-MAX                                     00009470
               MOVE 0.0331 TO WS-RATE                                   00009480
               IF VP-STATE NOT = 'A'                                    00009490
                   MOVE 'VP0002' TO VP-RESULT                           00009500
               ELSE IF VP-CHANNEL NOT = 'S'                             00009510
                   MOVE 'VP0003' TO VP-RESULT                           00009520
               ELSE IF VP-AMOUNT < WS-MIN                               00009530
                    OR VP-AMOUNT > WS-MAX                               00009540
                   MOVE 'VP0004' TO VP-RESULT                           00009550
               ELSE                                                     00009560
                   MOVE WS-RATE TO VP-RATE                              00009570
               END-IF END-IF END-IF                                     00009580
             WHEN 067                                                   00009590
               MOVE 606 TO WS-MIN                                       00009600
               MOVE 39544 TO WS-MAX                                     00009610
               MOVE 0.0342 TO WS-RATE                                   00009620
               IF VP-STATE NOT = 'A'                                    00009630
                   MOVE 'VP0002' TO VP-RESULT                           00009640
               ELSE IF VP-CHANNEL NOT = 'T'                             00009650
                   MOVE 'VP0003' TO VP-RESULT                           00009660
               ELSE IF VP-AMOUNT < WS-MIN                               00009670
                    OR VP-AMOUNT > WS-MAX                               00009680
                   MOVE 'VP0004' TO VP-RESULT                           00009690
               ELSE                                                     00009700
                   MOVE WS-RATE TO VP-RATE                              00009710
               END-IF END-IF END-IF                                     00009720
             WHEN 068                                                   00009730
               MOVE 613 TO WS-MIN                                       00009740
               MOVE 39588 TO WS-MAX                                     00009750
               MOVE 0.0353 TO WS-RATE                                   00009760
               IF VP-STATE NOT = 'A'                                    00009770
                   MOVE 'VP0002' TO VP-RESULT                           00009780
               ELSE IF VP-CHANNEL NOT = 'D'                             00009790
                   MOVE 'VP0003' TO VP-RESULT                           00009800
               ELSE IF VP-AMOUNT < WS-MIN                               00009810
                    OR VP-AMOUNT > WS-MAX                               00009820
                   MOVE 'VP0004' TO VP-RESULT                           00009830
               ELSE                                                     00009840
                   MOVE WS-RATE TO VP-RATE                              00009850
               END-IF END-IF END-IF                                     00009860
             WHEN 069                                                   00009870
               MOVE 620 TO WS-MIN                                       00009880
               MOVE 39632 TO WS-MAX                                     00009890
               MOVE 0.0364 TO WS-RATE                                   00009900
               IF VP-STATE NOT = 'A'                                    00009910
                   MOVE 'VP0002' TO VP-RESULT                           00009920
               ELSE IF VP-CHANNEL NOT = 'S'                             00009930
                   MOVE 'VP0003' TO VP-RESULT                           00009940
               ELSE IF VP-AMOUNT < WS-MIN                               00009950
                    OR VP-AMOUNT > WS-MAX                               00009960
                   MOVE 'VP0004' TO VP-RESULT                           00009970
               ELSE                                                     00009980
                   MOVE WS-RATE TO VP-RATE                              00009990
               END-IF END-IF END-IF                                     00010000
             WHEN 070                                                   00010010
               MOVE 627 TO WS-MIN                                       00010020
               MOVE 39676 TO WS-MAX                                     00010030
               MOVE 0.0375 TO WS-RATE                                   00010040
               IF VP-STATE NOT = 'A'                                    00010050
                   MOVE 'VP0002' TO VP-RESULT                           00010060
               ELSE IF VP-CHANNEL NOT = 'T'                             00010070
                   MOVE 'VP0003' TO VP-RESULT                           00010080
               ELSE IF VP-AMOUNT < WS-MIN                               00010090
                    OR VP-AMOUNT > WS-MAX                               00010100
                   MOVE 'VP0004' TO VP-RESULT                           00010110
               ELSE                                                     00010120
                   MOVE WS-RATE TO VP-RATE                              00010130
               END-IF END-IF END-IF                                     00010140
             WHEN 071                                                   00010150
               MOVE 634 TO WS-MIN                                       00010160
               MOVE 39720 TO WS-MAX                                     00010170
               MOVE 0.0386 TO WS-RATE                                   00010180
               IF VP-STATE NOT = 'A'                                    00010190
                   MOVE 'VP0002' TO VP-RESULT                           00010200
               ELSE IF VP-CHANNEL NOT = 'D'                             00010210
                   MOVE 'VP0003' TO VP-RESULT                           00010220
               ELSE IF VP-AMOUNT < WS-MIN                               00010230
                    OR VP-AMOUNT > WS-MAX                               00010240
                   MOVE 'VP0004' TO VP-RESULT                           00010250
               ELSE                                                     00010260
                   MOVE WS-RATE TO VP-RATE                              00010270
               END-IF END-IF END-IF                                     00010280
             WHEN 072                                                   00010290
               MOVE 641 TO WS-MIN                                       00010300
               MOVE 39764 TO WS-MAX                                     00010310
               MOVE 0.0397 TO WS-RATE                                   00010320
               IF VP-STATE NOT = 'A'                                    00010330
                   MOVE 'VP0002' TO VP-RESULT                           00010340
               ELSE IF VP-CHANNEL NOT = 'S'                             00010350
                   MOVE 'VP0003' TO VP-RESULT                           00010360
               ELSE IF VP-AMOUNT < WS-MIN                               00010370
                    OR VP-AMOUNT > WS-MAX                               00010380
                   MOVE 'VP0004' TO VP-RESULT                           00010390
               ELSE                                                     00010400
                   MOVE WS-RATE TO VP-RATE                              00010410
               END-IF END-IF END-IF                                     00010420
             WHEN 073                                                   00010430
               MOVE 648 TO WS-MIN                                       00010440
               MOVE 39808 TO WS-MAX                                     00010450
               MOVE 0.0408 TO WS-RATE                                   00010460
               IF VP-STATE NOT = 'A'                                    00010470
                   MOVE 'VP0002' TO VP-RESULT                           00010480
               ELSE IF VP-CHANNEL NOT = 'T'                             00010490
                   MOVE 'VP0003' TO VP-RESULT                           00010500
               ELSE IF VP-AMOUNT < WS-MIN                               00010510
                    OR VP-AMOUNT > WS-MAX                               00010520
                   MOVE 'VP0004' TO VP-RESULT                           00010530
               ELSE                                                     00010540
                   MOVE WS-RATE TO VP-RATE                              00010550
               END-IF END-IF END-IF                                     00010560
             WHEN 074                                                   00010570
               MOVE 655 TO WS-MIN                                       00010580
               MOVE 39852 TO WS-MAX                                     00010590
               MOVE 0.0419 TO WS-RATE                                   00010600
               IF VP-STATE NOT = 'A'                                    00010610
                   MOVE 'VP0002' TO VP-RESULT                           00010620
               ELSE IF VP-CHANNEL NOT = 'D'                             00010630
                   MOVE 'VP0003' TO VP-RESULT                           00010640
               ELSE IF VP-AMOUNT < WS-MIN                               00010650
                    OR VP-AMOUNT > WS-MAX                               00010660
                   MOVE 'VP0004' TO VP-RESULT                           00010670
               ELSE                                                     00010680
                   MOVE WS-RATE TO VP-RATE                              00010690
               END-IF END-IF END-IF                                     00010700
             WHEN 075                                                   00010710
               MOVE 662 TO WS-MIN                                       00010720
               MOVE 39896 TO WS-MAX                                     00010730
               MOVE 0.0430 TO WS-RATE                                   00010740
               IF VP-STATE NOT = 'A'                                    00010750
                   MOVE 'VP0002' TO VP-RESULT                           00010760
               ELSE IF VP-CHANNEL NOT = 'S'                             00010770
                   MOVE 'VP0003' TO VP-RESULT                           00010780
               ELSE IF VP-AMOUNT < WS-MIN                               00010790
                    OR VP-AMOUNT > WS-MAX                               00010800
                   MOVE 'VP0004' TO VP-RESULT                           00010810
               ELSE                                                     00010820
                   MOVE WS-RATE TO VP-RATE                              00010830
               END-IF END-IF END-IF                                     00010840
             WHEN 076                                                   00010850
               MOVE 669 TO WS-MIN                                       00010860
               MOVE 39940 TO WS-MAX                                     00010870
               MOVE 0.0441 TO WS-RATE                                   00010880
               IF VP-STATE NOT = 'A'                                    00010890
                   MOVE 'VP0002' TO VP-RESULT                           00010900
               ELSE IF VP-CHANNEL NOT = 'T'                             00010910
                   MOVE 'VP0003' TO VP-RESULT                           00010920
               ELSE IF VP-AMOUNT < WS-MIN                               00010930
                    OR VP-AMOUNT > WS-MAX                               00010940
                   MOVE 'VP0004' TO VP-RESULT                           00010950
               ELSE                                                     00010960
                   MOVE WS-RATE TO VP-RATE                              00010970
               END-IF END-IF END-IF                                     00010980
             WHEN 077                                                   00010990
               MOVE 676 TO WS-MIN                                       00011000
               MOVE 39984 TO WS-MAX                                     00011010
               MOVE 0.0452 TO WS-RATE                                   00011020
               IF VP-STATE NOT = 'A'                                    00011030
                   MOVE 'VP0002' TO VP-RESULT                           00011040
               ELSE IF VP-CHANNEL NOT = 'D'                             00011050
                   MOVE 'VP0003' TO VP-RESULT                           00011060
               ELSE IF VP-AMOUNT < WS-MIN                               00011070
                    OR VP-AMOUNT > WS-MAX                               00011080
                   MOVE 'VP0004' TO VP-RESULT                           00011090
               ELSE                                                     00011100
                   MOVE WS-RATE TO VP-RATE                              00011110
               END-IF END-IF END-IF                                     00011120
             WHEN 078                                                   00011130
               MOVE 683 TO WS-MIN                                       00011140
               MOVE 40028 TO WS-MAX                                     00011150
               MOVE 0.0463 TO WS-RATE                                   00011160
               IF VP-STATE NOT = 'A'                                    00011170
                   MOVE 'VP0002' TO VP-RESULT                           00011180
               ELSE IF VP-CHANNEL NOT = 'S'                             00011190
                   MOVE 'VP0003' TO VP-RESULT                           00011200
               ELSE IF VP-AMOUNT < WS-MIN                               00011210
                    OR VP-AMOUNT > WS-MAX                               00011220
                   MOVE 'VP0004' TO VP-RESULT                           00011230
               ELSE                                                     00011240
                   MOVE WS-RATE TO VP-RATE                              00011250
               END-IF END-IF END-IF                                     00011260
             WHEN 079                                                   00011270
               MOVE 690 TO WS-MIN                                       00011280
               MOVE 40072 TO WS-MAX                                     00011290
               MOVE 0.0474 TO WS-RATE                                   00011300
               IF VP-STATE NOT = 'A'                                    00011310
                   MOVE 'VP0002' TO VP-RESULT                           00011320
               ELSE IF VP-CHANNEL NOT = 'T'                             00011330
                   MOVE 'VP0003' TO VP-RESULT                           00011340
               ELSE IF VP-AMOUNT < WS-MIN                               00011350
                    OR VP-AMOUNT > WS-MAX                               00011360
                   MOVE 'VP0004' TO VP-RESULT                           00011370
               ELSE                                                     00011380
                   MOVE WS-RATE TO VP-RATE                              00011390
               END-IF END-IF END-IF                                     00011400
             WHEN 080                                                   00011410
               MOVE 697 TO WS-MIN                                       00011420
               MOVE 40116 TO WS-MAX                                     00011430
               MOVE 0.0485 TO WS-RATE                                   00011440
               IF VP-STATE NOT = 'A'                                    00011450
                   MOVE 'VP0002' TO VP-RESULT                           00011460
               ELSE IF VP-CHANNEL NOT = 'D'                             00011470
                   MOVE 'VP0003' TO VP-RESULT                           00011480
               ELSE IF VP-AMOUNT < WS-MIN                               00011490
                    OR VP-AMOUNT > WS-MAX                               00011500
                   MOVE 'VP0004' TO VP-RESULT                           00011510
               ELSE                                                     00011520
                   MOVE WS-RATE TO VP-RATE                              00011530
               END-IF END-IF END-IF                                     00011540
             WHEN 081                                                   00011550
               MOVE 704 TO WS-MIN                                       00011560
               MOVE 40160 TO WS-MAX                                     00011570
               MOVE 0.0496 TO WS-RATE                                   00011580
               IF VP-STATE NOT = 'A'                                    00011590
                   MOVE 'VP0002' TO VP-RESULT                           00011600
               ELSE IF VP-CHANNEL NOT = 'S'                             00011610
                   MOVE 'VP0003' TO VP-RESULT                           00011620
               ELSE IF VP-AMOUNT < WS-MIN                               00011630
                    OR VP-AMOUNT > WS-MAX                               00011640
                   MOVE 'VP0004' TO VP-RESULT                           00011650
               ELSE                                                     00011660
                   MOVE WS-RATE TO VP-RATE                              00011670
               END-IF END-IF END-IF                                     00011680
             WHEN 082                                                   00011690
               MOVE 711 TO WS-MIN                                       00011700
               MOVE 40204 TO WS-MAX                                     00011710
               MOVE 0.0507 TO WS-RATE                                   00011720
               IF VP-STATE NOT = 'A'                                    00011730
                   MOVE 'VP0002' TO VP-RESULT                           00011740
               ELSE IF VP-CHANNEL NOT = 'T'                             00011750
                   MOVE 'VP0003' TO VP-RESULT                           00011760
               ELSE IF VP-AMOUNT < WS-MIN                               00011770
                    OR VP-AMOUNT > WS-MAX                               00011780
                   MOVE 'VP0004' TO VP-RESULT                           00011790
               ELSE                                                     00011800
                   MOVE WS-RATE TO VP-RATE                              00011810
               END-IF END-IF END-IF                                     00011820
             WHEN 083                                                   00011830
               MOVE 718 TO WS-MIN                                       00011840
               MOVE 40248 TO WS-MAX                                     00011850
               MOVE 0.0518 TO WS-RATE                                   00011860
               IF VP-STATE NOT = 'A'                                    00011870
                   MOVE 'VP0002' TO VP-RESULT                           00011880
               ELSE IF VP-CHANNEL NOT = 'D'                             00011890
                   MOVE 'VP0003' TO VP-RESULT                           00011900
               ELSE IF VP-AMOUNT < WS-MIN                               00011910
                    OR VP-AMOUNT > WS-MAX                               00011920
                   MOVE 'VP0004' TO VP-RESULT                           00011930
               ELSE                                                     00011940
                   MOVE WS-RATE TO VP-RATE                              00011950
               END-IF END-IF END-IF                                     00011960
             WHEN 084                                                   00011970
               MOVE 725 TO WS-MIN                                       00011980
               MOVE 40292 TO WS-MAX                                     00011990
               MOVE 0.0529 TO WS-RATE                                   00012000
               IF VP-STATE NOT = 'A'                                    00012010
                   MOVE 'VP0002' TO VP-RESULT                           00012020
               ELSE IF VP-CHANNEL NOT = 'S'                             00012030
                   MOVE 'VP0003' TO VP-RESULT                           00012040
               ELSE IF VP-AMOUNT < WS-MIN                               00012050
                    OR VP-AMOUNT > WS-MAX                               00012060
                   MOVE 'VP0004' TO VP-RESULT                           00012070
               ELSE                                                     00012080
                   MOVE WS-RATE TO VP-RATE                              00012090
               END-IF END-IF END-IF                                     00012100
             WHEN 085                                                   00012110
               MOVE 732 TO WS-MIN                                       00012120
               MOVE 40336 TO WS-MAX                                     00012130
               MOVE 0.0540 TO WS-RATE                                   00012140
               IF VP-STATE NOT = 'A'                                    00012150
                   MOVE 'VP0002' TO VP-RESULT                           00012160
               ELSE IF VP-CHANNEL NOT = 'T'                             00012170
                   MOVE 'VP0003' TO VP-RESULT                           00012180
               ELSE IF VP-AMOUNT < WS-MIN                               00012190
                    OR VP-AMOUNT > WS-MAX                               00012200
                   MOVE 'VP0004' TO VP-RESULT                           00012210
               ELSE                                                     00012220
                   MOVE WS-RATE TO VP-RATE                              00012230
               END-IF END-IF END-IF                                     00012240
             WHEN 086                                                   00012250
               MOVE 739 TO WS-MIN                                       00012260
               MOVE 40380 TO WS-MAX                                     00012270
               MOVE 0.0551 TO WS-RATE                                   00012280
               IF VP-STATE NOT = 'A'                                    00012290
                   MOVE 'VP0002' TO VP-RESULT                           00012300
               ELSE IF VP-CHANNEL NOT = 'D'                             00012310
                   MOVE 'VP0003' TO VP-RESULT                           00012320
               ELSE IF VP-AMOUNT < WS-MIN                               00012330
                    OR VP-AMOUNT > WS-MAX                               00012340
                   MOVE 'VP0004' TO VP-RESULT                           00012350
               ELSE                                                     00012360
                   MOVE WS-RATE TO VP-RATE                              00012370
               END-IF END-IF END-IF                                     00012380
             WHEN 087                                                   00012390
               MOVE 746 TO WS-MIN                                       00012400
               MOVE 40424 TO WS-MAX                                     00012410
               MOVE 0.0562 TO WS-RATE                                   00012420
               IF VP-STATE NOT = 'A'                                    00012430
                   MOVE 'VP0002' TO VP-RESULT                           00012440
               ELSE IF VP-CHANNEL NOT = 'S'                             00012450
                   MOVE 'VP0003' TO VP-RESULT                           00012460
               ELSE IF VP-AMOUNT < WS-MIN                               00012470
                    OR VP-AMOUNT > WS-MAX                               00012480
                   MOVE 'VP0004' TO VP-RESULT                           00012490
               ELSE                                                     00012500
                   MOVE WS-RATE TO VP-RATE                              00012510
               END-IF END-IF END-IF                                     00012520
             WHEN 088                                                   00012530
               MOVE 753 TO WS-MIN                                       00012540
               MOVE 40468 TO WS-MAX                                     00012550
               MOVE 0.0573 TO WS-RATE                                   00012560
               IF VP-STATE NOT = 'A'                                    00012570
                   MOVE 'VP0002' TO VP-RESULT                           00012580
               ELSE IF VP-CHANNEL NOT = 'T'                             00012590
                   MOVE 'VP0003' TO VP-RESULT                           00012600
               ELSE IF VP-AMOUNT < WS-MIN                               00012610
                    OR VP-AMOUNT > WS-MAX                               00012620
                   MOVE 'VP0004' TO VP-RESULT                           00012630
               ELSE                                                     00012640
                   MOVE WS-RATE TO VP-RATE                              00012650
               END-IF END-IF END-IF                                     00012660
             WHEN 089                                                   00012670
               MOVE 760 TO WS-MIN                                       00012680
               MOVE 40512 TO WS-MAX                                     00012690
               MOVE 0.0584 TO WS-RATE                                   00012700
               IF VP-STATE NOT = 'A'                                    00012710
                   MOVE 'VP0002' TO VP-RESULT                           00012720
               ELSE IF VP-CHANNEL NOT = 'D'                             00012730
                   MOVE 'VP0003' TO VP-RESULT                           00012740
               ELSE IF VP-AMOUNT < WS-MIN                               00012750
                    OR VP-AMOUNT > WS-MAX                               00012760
                   MOVE 'VP0004' TO VP-RESULT                           00012770
               ELSE                                                     00012780
                   MOVE WS-RATE TO VP-RATE                              00012790
               END-IF END-IF END-IF                                     00012800
             WHEN 090                                                   00012810
               MOVE 767 TO WS-MIN                                       00012820
               MOVE 40556 TO WS-MAX                                     00012830
               MOVE 0.0595 TO WS-RATE                                   00012840
               IF VP-STATE NOT = 'A'                                    00012850
                   MOVE 'VP0002' TO VP-RESULT                           00012860
               ELSE IF VP-CHANNEL NOT = 'S'                             00012870
                   MOVE 'VP0003' TO VP-RESULT                           00012880
               ELSE IF VP-AMOUNT < WS-MIN                               00012890
                    OR VP-AMOUNT > WS-MAX                               00012900
                   MOVE 'VP0004' TO VP-RESULT                           00012910
               ELSE                                                     00012920
                   MOVE WS-RATE TO VP-RATE                              00012930
               END-IF END-IF END-IF                                     00012940
             WHEN 091                                                   00012950
               MOVE 774 TO WS-MIN                                       00012960
               MOVE 40600 TO WS-MAX                                     00012970
               MOVE 0.0606 TO WS-RATE                                   00012980
               IF VP-STATE NOT = 'A'                                    00012990
                   MOVE 'VP0002' TO VP-RESULT                           00013000
               ELSE IF VP-CHANNEL NOT = 'T'                             00013010
                   MOVE 'VP0003' TO VP-RESULT                           00013020
               ELSE IF VP-AMOUNT < WS-MIN                               00013030
                    OR VP-AMOUNT > WS-MAX                               00013040
                   MOVE 'VP0004' TO VP-RESULT                           00013050
               ELSE                                                     00013060
                   MOVE WS-RATE TO VP-RATE                              00013070
               END-IF END-IF END-IF                                     00013080
             WHEN 092                                                   00013090
               MOVE 781 TO WS-MIN                                       00013100
               MOVE 40644 TO WS-MAX                                     00013110
               MOVE 0.0617 TO WS-RATE                                   00013120
               IF VP-STATE NOT = 'A'                                    00013130
                   MOVE 'VP0002' TO VP-RESULT                           00013140
               ELSE IF VP-CHANNEL NOT = 'D'                             00013150
                   MOVE 'VP0003' TO VP-RESULT                           00013160
               ELSE IF VP-AMOUNT < WS-MIN                               00013170
                    OR VP-AMOUNT > WS-MAX                               00013180
                   MOVE 'VP0004' TO VP-RESULT                           00013190
               ELSE                                                     00013200
                   MOVE WS-RATE TO VP-RATE                              00013210
               END-IF END-IF END-IF                                     00013220
             WHEN 093                                                   00013230
               MOVE 788 TO WS-MIN                                       00013240
               MOVE 40688 TO WS-MAX                                     00013250
               MOVE 0.0628 TO WS-RATE                                   00013260
               IF VP-STATE NOT = 'A'                                    00013270
                   MOVE 'VP0002' TO VP-RESULT                           00013280
               ELSE IF VP-CHANNEL NOT = 'S'                             00013290
                   MOVE 'VP0003' TO VP-RESULT                           00013300
               ELSE IF VP-AMOUNT < WS-MIN                               00013310
                    OR VP-AMOUNT > WS-MAX                               00013320
                   MOVE 'VP0004' TO VP-RESULT                           00013330
               ELSE                                                     00013340
                   MOVE WS-RATE TO VP-RATE                              00013350
               END-IF END-IF END-IF                                     00013360
             WHEN 094                                                   00013370
               MOVE 795 TO WS-MIN                                       00013380
               MOVE 40732 TO WS-MAX                                     00013390
               MOVE 0.0639 TO WS-RATE                                   00013400
               IF VP-STATE NOT = 'A'                                    00013410
                   MOVE 'VP0002' TO VP-RESULT                           00013420
               ELSE IF VP-CHANNEL NOT = 'T'                             00013430
                   MOVE 'VP0003' TO VP-RESULT                           00013440
               ELSE IF VP-AMOUNT < WS-MIN                               00013450
                    OR VP-AMOUNT > WS-MAX                               00013460
                   MOVE 'VP0004' TO VP-RESULT                           00013470
               ELSE                                                     00013480
                   MOVE WS-RATE TO VP-RATE                              00013490
               END-IF END-IF END-IF                                     00013500
             WHEN 095                                                   00013510
               MOVE 802 TO WS-MIN                                       00013520
               MOVE 40776 TO WS-MAX                                     00013530
               MOVE 0.0650 TO WS-RATE                                   00013540
               IF VP-STATE NOT = 'A'                                    00013550
                   MOVE 'VP0002' TO VP-RESULT                           00013560
               ELSE IF VP-CHANNEL NOT = 'D'                             00013570
                   MOVE 'VP0003' TO VP-RESULT                           00013580
               ELSE IF VP-AMOUNT < WS-MIN                               00013590
                    OR VP-AMOUNT > WS-MAX                               00013600
                   MOVE 'VP0004' TO VP-RESULT                           00013610
               ELSE                                                     00013620
                   MOVE WS-RATE TO VP-RATE                              00013630
               END-IF END-IF END-IF                                     00013640
             WHEN 096                                                   00013650
               MOVE 809 TO WS-MIN                                       00013660
               MOVE 40820 TO WS-MAX                                     00013670
               MOVE 0.0661 TO WS-RATE                                   00013680
               IF VP-STATE NOT = 'A'                                    00013690
                   MOVE 'VP0002' TO VP-RESULT                           00013700
               ELSE IF VP-CHANNEL NOT = 'S'                             00013710
                   MOVE 'VP0003' TO VP-RESULT                           00013720
               ELSE IF VP-AMOUNT < WS-MIN                               00013730
                    OR VP-AMOUNT > WS-MAX                               00013740
                   MOVE 'VP0004' TO VP-RESULT                           00013750
               ELSE                                                     00013760
                   MOVE WS-RATE TO VP-RATE                              00013770
               END-IF END-IF END-IF                                     00013780
             WHEN 097                                                   00013790
               MOVE 816 TO WS-MIN                                       00013800
               MOVE 40864 TO WS-MAX                                     00013810
               MOVE 0.0672 TO WS-RATE                                   00013820
               IF VP-STATE NOT = 'A'                                    00013830
                   MOVE 'VP0002' TO VP-RESULT                           00013840
               ELSE IF VP-CHANNEL NOT = 'T'                             00013850
                   MOVE 'VP0003' TO VP-RESULT                           00013860
               ELSE IF VP-AMOUNT < WS-MIN                               00013870
                    OR VP-AMOUNT > WS-MAX                               00013880
                   MOVE 'VP0004' TO VP-RESULT                           00013890
               ELSE                                                     00013900
                   MOVE WS-RATE TO VP-RATE                              00013910
               END-IF END-IF END-IF                                     00013920
             WHEN 098                                                   00013930
               MOVE 823 TO WS-MIN                                       00013940
               MOVE 40908 TO WS-MAX                                     00013950
               MOVE 0.0683 TO WS-RATE                                   00013960
               IF VP-STATE NOT = 'A'                                    00013970
                   MOVE 'VP0002' TO VP-RESULT                           00013980
               ELSE IF VP-CHANNEL NOT = 'D'                             00013990
                   MOVE 'VP0003' TO VP-RESULT                           00014000
               ELSE IF VP-AMOUNT < WS-MIN                               00014010
                    OR VP-AMOUNT > WS-MAX                               00014020
                   MOVE 'VP0004' TO VP-RESULT                           00014030
               ELSE                                                     00014040
                   MOVE WS-RATE TO VP-RATE                              00014050
               END-IF END-IF END-IF                                     00014060
             WHEN 099                                                   00014070
               MOVE 830 TO WS-MIN                                       00014080
               MOVE 40952 TO WS-MAX                                     00014090
               MOVE 0.0694 TO WS-RATE                                   00014100
               IF VP-STATE NOT = 'A'                                    00014110
                   MOVE 'VP0002' TO VP-RESULT                           00014120
               ELSE IF VP-CHANNEL NOT = 'S'                             00014130
                   MOVE 'VP0003' TO VP-RESULT                           00014140
               ELSE IF VP-AMOUNT < WS-MIN                               00014150
                    OR VP-AMOUNT > WS-MAX                               00014160
                   MOVE 'VP0004' TO VP-RESULT                           00014170
               ELSE                                                     00014180
                   MOVE WS-RATE TO VP-RATE                              00014190
               END-IF END-IF END-IF                                     00014200
             WHEN 100                                                   00014210
               MOVE 837 TO WS-MIN                                       00014220
               MOVE 40996 TO WS-MAX                                     00014230
               MOVE 0.0705 TO WS-RATE                                   00014240
               IF VP-STATE NOT = 'A'                                    00014250
                   MOVE 'VP0002' TO VP-RESULT                           00014260
               ELSE IF VP-CHANNEL NOT = 'T'                             00014270
                   MOVE 'VP0003' TO VP-RESULT                           00014280
               ELSE IF VP-AMOUNT < WS-MIN                               00014290
                    OR VP-AMOUNT > WS-MAX                               00014300
                   MOVE 'VP0004' TO VP-RESULT                           00014310
               ELSE                                                     00014320
                   MOVE WS-RATE TO VP-RATE                              00014330
               END-IF END-IF END-IF                                     00014340
             WHEN 101                                                   00014350
               MOVE 844 TO WS-MIN                                       00014360
               MOVE 41040 TO WS-MAX                                     00014370
               MOVE 0.0716 TO WS-RATE                                   00014380
               IF VP-STATE NOT = 'A'                                    00014390
                   MOVE 'VP0002' TO VP-RESULT                           00014400
               ELSE IF VP-CHANNEL NOT = 'D'                             00014410
                   MOVE 'VP0003' TO VP-RESULT                           00014420
               ELSE IF VP-AMOUNT < WS-MIN                               00014430
                    OR VP-AMOUNT > WS-MAX                               00014440
                   MOVE 'VP0004' TO VP-RESULT                           00014450
               ELSE                                                     00014460
                   MOVE WS-RATE TO VP-RATE                              00014470
               END-IF END-IF END-IF                                     00014480
             WHEN 102                                                   00014490
               MOVE 851 TO WS-MIN                                       00014500
               MOVE 41084 TO WS-MAX                                     00014510
               MOVE 0.0727 TO WS-RATE                                   00014520
               IF VP-STATE NOT = 'A'                                    00014530
                   MOVE 'VP0002' TO VP-RESULT                           00014540
               ELSE IF VP-CHANNEL NOT = 'S'                             00014550
                   MOVE 'VP0003' TO VP-RESULT                           00014560
               ELSE IF VP-AMOUNT < WS-MIN                               00014570
                    OR VP-AMOUNT > WS-MAX                               00014580
                   MOVE 'VP0004' TO VP-RESULT                           00014590
               ELSE                                                     00014600
                   MOVE WS-RATE TO VP-RATE                              00014610
               END-IF END-IF END-IF                                     00014620
             WHEN 103                                                   00014630
               MOVE 858 TO WS-MIN                                       00014640
               MOVE 41128 TO WS-MAX                                     00014650
               MOVE 0.0738 TO WS-RATE                                   00014660
               IF VP-STATE NOT = 'A'                                    00014670
                   MOVE 'VP0002' TO VP-RESULT                           00014680
               ELSE IF VP-CHANNEL NOT = 'T'                             00014690
                   MOVE 'VP0003' TO VP-RESULT                           00014700
               ELSE IF VP-AMOUNT < WS-MIN                               00014710
                    OR VP-AMOUNT > WS-MAX                               00014720
                   MOVE 'VP0004' TO VP-RESULT                           00014730
               ELSE                                                     00014740
                   MOVE WS-RATE TO VP-RATE                              00014750
               END-IF END-IF END-IF                                     00014760
             WHEN 104                                                   00014770
               MOVE 865 TO WS-MIN                                       00014780
               MOVE 41172 TO WS-MAX                                     00014790
               MOVE 0.0749 TO WS-RATE                                   00014800
               IF VP-STATE NOT = 'A'                                    00014810
                   MOVE 'VP0002' TO VP-RESULT                           00014820
               ELSE IF VP-CHANNEL NOT = 'D'                             00014830
                   MOVE 'VP0003' TO VP-RESULT                           00014840
               ELSE IF VP-AMOUNT < WS-MIN                               00014850
                    OR VP-AMOUNT > WS-MAX                               00014860
                   MOVE 'VP0004' TO VP-RESULT                           00014870
               ELSE                                                     00014880
                   MOVE WS-RATE TO VP-RATE                              00014890
               END-IF END-IF END-IF                                     00014900
             WHEN 105                                                   00014910
               MOVE 872 TO WS-MIN                                       00014920
               MOVE 41216 TO WS-MAX                                     00014930
               MOVE 0.0760 TO WS-RATE                                   00014940
               IF VP-STATE NOT = 'A'                                    00014950
                   MOVE 'VP0002' TO VP-RESULT                           00014960
               ELSE IF VP-CHANNEL NOT = 'S'                             00014970
                   MOVE 'VP0003' TO VP-RESULT                           00014980
               ELSE IF VP-AMOUNT < WS-MIN                               00014990
                    OR VP-AMOUNT > WS-MAX                               00015000
                   MOVE 'VP0004' TO VP-RESULT                           00015010
               ELSE                                                     00015020
                   MOVE WS-RATE TO VP-RATE                              00015030
               END-IF END-IF END-IF                                     00015040
             WHEN OTHER                                                 00015050
               MOVE 'VP0006' TO VP-RESULT                               00015060
           END-EVALUATE.                                                00015070
