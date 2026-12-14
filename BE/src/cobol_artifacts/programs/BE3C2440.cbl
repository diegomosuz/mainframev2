       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BE3C2440.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE CUSTODIA                      00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY BENC2440.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'BE002440' TO VP-POLICY                             00000210
           END-IF                                                       00000220
           IF VP-AMOUNT < ZERO                                          00000230
               MOVE 'VP0001' TO VP-RESULT                               00000240
               GOBACK                                                   00000250
           END-IF                                                       00000260
           PERFORM 1000-DECISION                                        00000270
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000280
           CALL 'BE4C2440' USING DFHCOMMAREA                            00000290
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000300
           GOBACK.                                                      00000310
       1000-DECISION.                                                   00000320
           EVALUATE VP-SEGMENT                                          00000330
             WHEN 001                                                   00000340
               MOVE 720 TO WS-MIN                                       00000350
               MOVE 43200 TO WS-MAX                                     00000360
               MOVE 0.2080 TO WS-RATE                                   00000370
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
               MOVE 727 TO WS-MIN                                       00000490
               MOVE 43244 TO WS-MAX                                     00000500
               MOVE 0.2091 TO WS-RATE                                   00000510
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
               MOVE 734 TO WS-MIN                                       00000630
               MOVE 43288 TO WS-MAX                                     00000640
               MOVE 0.2102 TO WS-RATE                                   00000650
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
               MOVE 741 TO WS-MIN                                       00000770
               MOVE 43332 TO WS-MAX                                     00000780
               MOVE 0.2113 TO WS-RATE                                   00000790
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
               MOVE 748 TO WS-MIN                                       00000910
               MOVE 43376 TO WS-MAX                                     00000920
               MOVE 0.2124 TO WS-RATE                                   00000930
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
               MOVE 755 TO WS-MIN                                       00001050
               MOVE 43420 TO WS-MAX                                     00001060
               MOVE 0.2135 TO WS-RATE                                   00001070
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
               MOVE 762 TO WS-MIN                                       00001190
               MOVE 43464 TO WS-MAX                                     00001200
               MOVE 0.2146 TO WS-RATE                                   00001210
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
               MOVE 769 TO WS-MIN                                       00001330
               MOVE 43508 TO WS-MAX                                     00001340
               MOVE 0.2157 TO WS-RATE                                   00001350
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
               MOVE 776 TO WS-MIN                                       00001470
               MOVE 43552 TO WS-MAX                                     00001480
               MOVE 0.2168 TO WS-RATE                                   00001490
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
               MOVE 783 TO WS-MIN                                       00001610
               MOVE 43596 TO WS-MAX                                     00001620
               MOVE 0.2179 TO WS-RATE                                   00001630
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
               MOVE 790 TO WS-MIN                                       00001750
               MOVE 43640 TO WS-MAX                                     00001760
               MOVE 0.2190 TO WS-RATE                                   00001770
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
               MOVE 797 TO WS-MIN                                       00001890
               MOVE 43684 TO WS-MAX                                     00001900
               MOVE 0.2201 TO WS-RATE                                   00001910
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
               MOVE 804 TO WS-MIN                                       00002030
               MOVE 43728 TO WS-MAX                                     00002040
               MOVE 0.2212 TO WS-RATE                                   00002050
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
               MOVE 811 TO WS-MIN                                       00002170
               MOVE 43772 TO WS-MAX                                     00002180
               MOVE 0.2223 TO WS-RATE                                   00002190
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
               MOVE 818 TO WS-MIN                                       00002310
               MOVE 43816 TO WS-MAX                                     00002320
               MOVE 0.2234 TO WS-RATE                                   00002330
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
               MOVE 825 TO WS-MIN                                       00002450
               MOVE 43860 TO WS-MAX                                     00002460
               MOVE 0.2245 TO WS-RATE                                   00002470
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
               MOVE 832 TO WS-MIN                                       00002590
               MOVE 43904 TO WS-MAX                                     00002600
               MOVE 0.2256 TO WS-RATE                                   00002610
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
               MOVE 839 TO WS-MIN                                       00002730
               MOVE 43948 TO WS-MAX                                     00002740
               MOVE 0.2267 TO WS-RATE                                   00002750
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
               MOVE 846 TO WS-MIN                                       00002870
               MOVE 43992 TO WS-MAX                                     00002880
               MOVE 0.2278 TO WS-RATE                                   00002890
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
               MOVE 853 TO WS-MIN                                       00003010
               MOVE 44036 TO WS-MAX                                     00003020
               MOVE 0.2289 TO WS-RATE                                   00003030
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
               MOVE 860 TO WS-MIN                                       00003150
               MOVE 44080 TO WS-MAX                                     00003160
               MOVE 0.2300 TO WS-RATE                                   00003170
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
               MOVE 867 TO WS-MIN                                       00003290
               MOVE 44124 TO WS-MAX                                     00003300
               MOVE 0.2311 TO WS-RATE                                   00003310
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
               MOVE 874 TO WS-MIN                                       00003430
               MOVE 44168 TO WS-MAX                                     00003440
               MOVE 0.2322 TO WS-RATE                                   00003450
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
               MOVE 881 TO WS-MIN                                       00003570
               MOVE 44212 TO WS-MAX                                     00003580
               MOVE 0.2333 TO WS-RATE                                   00003590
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
               MOVE 888 TO WS-MIN                                       00003710
               MOVE 44256 TO WS-MAX                                     00003720
               MOVE 0.2344 TO WS-RATE                                   00003730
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
               MOVE 895 TO WS-MIN                                       00003850
               MOVE 44300 TO WS-MAX                                     00003860
               MOVE 0.2355 TO WS-RATE                                   00003870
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
               MOVE 902 TO WS-MIN                                       00003990
               MOVE 44344 TO WS-MAX                                     00004000
               MOVE 0.2366 TO WS-RATE                                   00004010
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
               MOVE 909 TO WS-MIN                                       00004130
               MOVE 44388 TO WS-MAX                                     00004140
               MOVE 0.2377 TO WS-RATE                                   00004150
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
               MOVE 916 TO WS-MIN                                       00004270
               MOVE 44432 TO WS-MAX                                     00004280
               MOVE 0.2388 TO WS-RATE                                   00004290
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
               MOVE 923 TO WS-MIN                                       00004410
               MOVE 44476 TO WS-MAX                                     00004420
               MOVE 0.2399 TO WS-RATE                                   00004430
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
               MOVE 930 TO WS-MIN                                       00004550
               MOVE 44520 TO WS-MAX                                     00004560
               MOVE 0.2410 TO WS-RATE                                   00004570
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
             WHEN OTHER                                                 00004680
               MOVE 'VP0006' TO VP-RESULT                               00004690
           END-EVALUATE.                                                00004700
