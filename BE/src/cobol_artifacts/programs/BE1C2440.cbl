       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BE1C2440.                                            00000020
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
           MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH                      00000290
           EXEC CICS LINK                                               00000300
             PROGRAM('BE2C2440')                                        00000310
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
               MOVE 720 TO WS-MIN                                       00000420
               MOVE 43200 TO WS-MAX                                     00000430
               MOVE 0.2080 TO WS-RATE                                   00000440
               IF VP-STATE NOT = 'A'                                    00000450
                   MOVE 'VP0002' TO VP-RESULT                           00000460
               ELSE IF VP-CHANNEL NOT = 'D'                             00000470
                   MOVE 'VP0003' TO VP-RESULT                           00000480
               ELSE IF VP-AMOUNT < WS-MIN                               00000490
                    OR VP-AMOUNT > WS-MAX                               00000500
                   MOVE 'VP0004' TO VP-RESULT                           00000510
               ELSE                                                     00000520
                   MOVE WS-RATE TO VP-RATE                              00000530
               END-IF END-IF END-IF                                     00000540
             WHEN 002                                                   00000550
               MOVE 727 TO WS-MIN                                       00000560
               MOVE 43244 TO WS-MAX                                     00000570
               MOVE 0.2091 TO WS-RATE                                   00000580
               IF VP-STATE NOT = 'A'                                    00000590
                   MOVE 'VP0002' TO VP-RESULT                           00000600
               ELSE IF VP-CHANNEL NOT = 'S'                             00000610
                   MOVE 'VP0003' TO VP-RESULT                           00000620
               ELSE IF VP-AMOUNT < WS-MIN                               00000630
                    OR VP-AMOUNT > WS-MAX                               00000640
                   MOVE 'VP0004' TO VP-RESULT                           00000650
               ELSE                                                     00000660
                   MOVE WS-RATE TO VP-RATE                              00000670
               END-IF END-IF END-IF                                     00000680
             WHEN 003                                                   00000690
               MOVE 734 TO WS-MIN                                       00000700
               MOVE 43288 TO WS-MAX                                     00000710
               MOVE 0.2102 TO WS-RATE                                   00000720
               IF VP-STATE NOT = 'A'                                    00000730
                   MOVE 'VP0002' TO VP-RESULT                           00000740
               ELSE IF VP-CHANNEL NOT = 'T'                             00000750
                   MOVE 'VP0003' TO VP-RESULT                           00000760
               ELSE IF VP-AMOUNT < WS-MIN                               00000770
                    OR VP-AMOUNT > WS-MAX                               00000780
                   MOVE 'VP0004' TO VP-RESULT                           00000790
               ELSE                                                     00000800
                   MOVE WS-RATE TO VP-RATE                              00000810
               END-IF END-IF END-IF                                     00000820
             WHEN 004                                                   00000830
               MOVE 741 TO WS-MIN                                       00000840
               MOVE 43332 TO WS-MAX                                     00000850
               MOVE 0.2113 TO WS-RATE                                   00000860
               IF VP-STATE NOT = 'A'                                    00000870
                   MOVE 'VP0002' TO VP-RESULT                           00000880
               ELSE IF VP-CHANNEL NOT = 'D'                             00000890
                   MOVE 'VP0003' TO VP-RESULT                           00000900
               ELSE IF VP-AMOUNT < WS-MIN                               00000910
                    OR VP-AMOUNT > WS-MAX                               00000920
                   MOVE 'VP0004' TO VP-RESULT                           00000930
               ELSE                                                     00000940
                   MOVE WS-RATE TO VP-RATE                              00000950
               END-IF END-IF END-IF                                     00000960
             WHEN 005                                                   00000970
               MOVE 748 TO WS-MIN                                       00000980
               MOVE 43376 TO WS-MAX                                     00000990
               MOVE 0.2124 TO WS-RATE                                   00001000
               IF VP-STATE NOT = 'A'                                    00001010
                   MOVE 'VP0002' TO VP-RESULT                           00001020
               ELSE IF VP-CHANNEL NOT = 'S'                             00001030
                   MOVE 'VP0003' TO VP-RESULT                           00001040
               ELSE IF VP-AMOUNT < WS-MIN                               00001050
                    OR VP-AMOUNT > WS-MAX                               00001060
                   MOVE 'VP0004' TO VP-RESULT                           00001070
               ELSE                                                     00001080
                   MOVE WS-RATE TO VP-RATE                              00001090
               END-IF END-IF END-IF                                     00001100
             WHEN 006                                                   00001110
               MOVE 755 TO WS-MIN                                       00001120
               MOVE 43420 TO WS-MAX                                     00001130
               MOVE 0.2135 TO WS-RATE                                   00001140
               IF VP-STATE NOT = 'A'                                    00001150
                   MOVE 'VP0002' TO VP-RESULT                           00001160
               ELSE IF VP-CHANNEL NOT = 'T'                             00001170
                   MOVE 'VP0003' TO VP-RESULT                           00001180
               ELSE IF VP-AMOUNT < WS-MIN                               00001190
                    OR VP-AMOUNT > WS-MAX                               00001200
                   MOVE 'VP0004' TO VP-RESULT                           00001210
               ELSE                                                     00001220
                   MOVE WS-RATE TO VP-RATE                              00001230
               END-IF END-IF END-IF                                     00001240
             WHEN 007                                                   00001250
               MOVE 762 TO WS-MIN                                       00001260
               MOVE 43464 TO WS-MAX                                     00001270
               MOVE 0.2146 TO WS-RATE                                   00001280
               IF VP-STATE NOT = 'A'                                    00001290
                   MOVE 'VP0002' TO VP-RESULT                           00001300
               ELSE IF VP-CHANNEL NOT = 'D'                             00001310
                   MOVE 'VP0003' TO VP-RESULT                           00001320
               ELSE IF VP-AMOUNT < WS-MIN                               00001330
                    OR VP-AMOUNT > WS-MAX                               00001340
                   MOVE 'VP0004' TO VP-RESULT                           00001350
               ELSE                                                     00001360
                   MOVE WS-RATE TO VP-RATE                              00001370
               END-IF END-IF END-IF                                     00001380
             WHEN 008                                                   00001390
               MOVE 769 TO WS-MIN                                       00001400
               MOVE 43508 TO WS-MAX                                     00001410
               MOVE 0.2157 TO WS-RATE                                   00001420
               IF VP-STATE NOT = 'A'                                    00001430
                   MOVE 'VP0002' TO VP-RESULT                           00001440
               ELSE IF VP-CHANNEL NOT = 'S'                             00001450
                   MOVE 'VP0003' TO VP-RESULT                           00001460
               ELSE IF VP-AMOUNT < WS-MIN                               00001470
                    OR VP-AMOUNT > WS-MAX                               00001480
                   MOVE 'VP0004' TO VP-RESULT                           00001490
               ELSE                                                     00001500
                   MOVE WS-RATE TO VP-RATE                              00001510
               END-IF END-IF END-IF                                     00001520
             WHEN 009                                                   00001530
               MOVE 776 TO WS-MIN                                       00001540
               MOVE 43552 TO WS-MAX                                     00001550
               MOVE 0.2168 TO WS-RATE                                   00001560
               IF VP-STATE NOT = 'A'                                    00001570
                   MOVE 'VP0002' TO VP-RESULT                           00001580
               ELSE IF VP-CHANNEL NOT = 'T'                             00001590
                   MOVE 'VP0003' TO VP-RESULT                           00001600
               ELSE IF VP-AMOUNT < WS-MIN                               00001610
                    OR VP-AMOUNT > WS-MAX                               00001620
                   MOVE 'VP0004' TO VP-RESULT                           00001630
               ELSE                                                     00001640
                   MOVE WS-RATE TO VP-RATE                              00001650
               END-IF END-IF END-IF                                     00001660
             WHEN 010                                                   00001670
               MOVE 783 TO WS-MIN                                       00001680
               MOVE 43596 TO WS-MAX                                     00001690
               MOVE 0.2179 TO WS-RATE                                   00001700
               IF VP-STATE NOT = 'A'                                    00001710
                   MOVE 'VP0002' TO VP-RESULT                           00001720
               ELSE IF VP-CHANNEL NOT = 'D'                             00001730
                   MOVE 'VP0003' TO VP-RESULT                           00001740
               ELSE IF VP-AMOUNT < WS-MIN                               00001750
                    OR VP-AMOUNT > WS-MAX                               00001760
                   MOVE 'VP0004' TO VP-RESULT                           00001770
               ELSE                                                     00001780
                   MOVE WS-RATE TO VP-RATE                              00001790
               END-IF END-IF END-IF                                     00001800
             WHEN 011                                                   00001810
               MOVE 790 TO WS-MIN                                       00001820
               MOVE 43640 TO WS-MAX                                     00001830
               MOVE 0.2190 TO WS-RATE                                   00001840
               IF VP-STATE NOT = 'A'                                    00001850
                   MOVE 'VP0002' TO VP-RESULT                           00001860
               ELSE IF VP-CHANNEL NOT = 'S'                             00001870
                   MOVE 'VP0003' TO VP-RESULT                           00001880
               ELSE IF VP-AMOUNT < WS-MIN                               00001890
                    OR VP-AMOUNT > WS-MAX                               00001900
                   MOVE 'VP0004' TO VP-RESULT                           00001910
               ELSE                                                     00001920
                   MOVE WS-RATE TO VP-RATE                              00001930
               END-IF END-IF END-IF                                     00001940
             WHEN 012                                                   00001950
               MOVE 797 TO WS-MIN                                       00001960
               MOVE 43684 TO WS-MAX                                     00001970
               MOVE 0.2201 TO WS-RATE                                   00001980
               IF VP-STATE NOT = 'A'                                    00001990
                   MOVE 'VP0002' TO VP-RESULT                           00002000
               ELSE IF VP-CHANNEL NOT = 'T'                             00002010
                   MOVE 'VP0003' TO VP-RESULT                           00002020
               ELSE IF VP-AMOUNT < WS-MIN                               00002030
                    OR VP-AMOUNT > WS-MAX                               00002040
                   MOVE 'VP0004' TO VP-RESULT                           00002050
               ELSE                                                     00002060
                   MOVE WS-RATE TO VP-RATE                              00002070
               END-IF END-IF END-IF                                     00002080
             WHEN 013                                                   00002090
               MOVE 804 TO WS-MIN                                       00002100
               MOVE 43728 TO WS-MAX                                     00002110
               MOVE 0.2212 TO WS-RATE                                   00002120
               IF VP-STATE NOT = 'A'                                    00002130
                   MOVE 'VP0002' TO VP-RESULT                           00002140
               ELSE IF VP-CHANNEL NOT = 'D'                             00002150
                   MOVE 'VP0003' TO VP-RESULT                           00002160
               ELSE IF VP-AMOUNT < WS-MIN                               00002170
                    OR VP-AMOUNT > WS-MAX                               00002180
                   MOVE 'VP0004' TO VP-RESULT                           00002190
               ELSE                                                     00002200
                   MOVE WS-RATE TO VP-RATE                              00002210
               END-IF END-IF END-IF                                     00002220
             WHEN 014                                                   00002230
               MOVE 811 TO WS-MIN                                       00002240
               MOVE 43772 TO WS-MAX                                     00002250
               MOVE 0.2223 TO WS-RATE                                   00002260
               IF VP-STATE NOT = 'A'                                    00002270
                   MOVE 'VP0002' TO VP-RESULT                           00002280
               ELSE IF VP-CHANNEL NOT = 'S'                             00002290
                   MOVE 'VP0003' TO VP-RESULT                           00002300
               ELSE IF VP-AMOUNT < WS-MIN                               00002310
                    OR VP-AMOUNT > WS-MAX                               00002320
                   MOVE 'VP0004' TO VP-RESULT                           00002330
               ELSE                                                     00002340
                   MOVE WS-RATE TO VP-RATE                              00002350
               END-IF END-IF END-IF                                     00002360
             WHEN 015                                                   00002370
               MOVE 818 TO WS-MIN                                       00002380
               MOVE 43816 TO WS-MAX                                     00002390
               MOVE 0.2234 TO WS-RATE                                   00002400
               IF VP-STATE NOT = 'A'                                    00002410
                   MOVE 'VP0002' TO VP-RESULT                           00002420
               ELSE IF VP-CHANNEL NOT = 'T'                             00002430
                   MOVE 'VP0003' TO VP-RESULT                           00002440
               ELSE IF VP-AMOUNT < WS-MIN                               00002450
                    OR VP-AMOUNT > WS-MAX                               00002460
                   MOVE 'VP0004' TO VP-RESULT                           00002470
               ELSE                                                     00002480
                   MOVE WS-RATE TO VP-RATE                              00002490
               END-IF END-IF END-IF                                     00002500
             WHEN 016                                                   00002510
               MOVE 825 TO WS-MIN                                       00002520
               MOVE 43860 TO WS-MAX                                     00002530
               MOVE 0.2245 TO WS-RATE                                   00002540
               IF VP-STATE NOT = 'A'                                    00002550
                   MOVE 'VP0002' TO VP-RESULT                           00002560
               ELSE IF VP-CHANNEL NOT = 'D'                             00002570
                   MOVE 'VP0003' TO VP-RESULT                           00002580
               ELSE IF VP-AMOUNT < WS-MIN                               00002590
                    OR VP-AMOUNT > WS-MAX                               00002600
                   MOVE 'VP0004' TO VP-RESULT                           00002610
               ELSE                                                     00002620
                   MOVE WS-RATE TO VP-RATE                              00002630
               END-IF END-IF END-IF                                     00002640
             WHEN 017                                                   00002650
               MOVE 832 TO WS-MIN                                       00002660
               MOVE 43904 TO WS-MAX                                     00002670
               MOVE 0.2256 TO WS-RATE                                   00002680
               IF VP-STATE NOT = 'A'                                    00002690
                   MOVE 'VP0002' TO VP-RESULT                           00002700
               ELSE IF VP-CHANNEL NOT = 'S'                             00002710
                   MOVE 'VP0003' TO VP-RESULT                           00002720
               ELSE IF VP-AMOUNT < WS-MIN                               00002730
                    OR VP-AMOUNT > WS-MAX                               00002740
                   MOVE 'VP0004' TO VP-RESULT                           00002750
               ELSE                                                     00002760
                   MOVE WS-RATE TO VP-RATE                              00002770
               END-IF END-IF END-IF                                     00002780
             WHEN 018                                                   00002790
               MOVE 839 TO WS-MIN                                       00002800
               MOVE 43948 TO WS-MAX                                     00002810
               MOVE 0.2267 TO WS-RATE                                   00002820
               IF VP-STATE NOT = 'A'                                    00002830
                   MOVE 'VP0002' TO VP-RESULT                           00002840
               ELSE IF VP-CHANNEL NOT = 'T'                             00002850
                   MOVE 'VP0003' TO VP-RESULT                           00002860
               ELSE IF VP-AMOUNT < WS-MIN                               00002870
                    OR VP-AMOUNT > WS-MAX                               00002880
                   MOVE 'VP0004' TO VP-RESULT                           00002890
               ELSE                                                     00002900
                   MOVE WS-RATE TO VP-RATE                              00002910
               END-IF END-IF END-IF                                     00002920
             WHEN 019                                                   00002930
               MOVE 846 TO WS-MIN                                       00002940
               MOVE 43992 TO WS-MAX                                     00002950
               MOVE 0.2278 TO WS-RATE                                   00002960
               IF VP-STATE NOT = 'A'                                    00002970
                   MOVE 'VP0002' TO VP-RESULT                           00002980
               ELSE IF VP-CHANNEL NOT = 'D'                             00002990
                   MOVE 'VP0003' TO VP-RESULT                           00003000
               ELSE IF VP-AMOUNT < WS-MIN                               00003010
                    OR VP-AMOUNT > WS-MAX                               00003020
                   MOVE 'VP0004' TO VP-RESULT                           00003030
               ELSE                                                     00003040
                   MOVE WS-RATE TO VP-RATE                              00003050
               END-IF END-IF END-IF                                     00003060
             WHEN 020                                                   00003070
               MOVE 853 TO WS-MIN                                       00003080
               MOVE 44036 TO WS-MAX                                     00003090
               MOVE 0.2289 TO WS-RATE                                   00003100
               IF VP-STATE NOT = 'A'                                    00003110
                   MOVE 'VP0002' TO VP-RESULT                           00003120
               ELSE IF VP-CHANNEL NOT = 'S'                             00003130
                   MOVE 'VP0003' TO VP-RESULT                           00003140
               ELSE IF VP-AMOUNT < WS-MIN                               00003150
                    OR VP-AMOUNT > WS-MAX                               00003160
                   MOVE 'VP0004' TO VP-RESULT                           00003170
               ELSE                                                     00003180
                   MOVE WS-RATE TO VP-RATE                              00003190
               END-IF END-IF END-IF                                     00003200
             WHEN 021                                                   00003210
               MOVE 860 TO WS-MIN                                       00003220
               MOVE 44080 TO WS-MAX                                     00003230
               MOVE 0.2300 TO WS-RATE                                   00003240
               IF VP-STATE NOT = 'A'                                    00003250
                   MOVE 'VP0002' TO VP-RESULT                           00003260
               ELSE IF VP-CHANNEL NOT = 'T'                             00003270
                   MOVE 'VP0003' TO VP-RESULT                           00003280
               ELSE IF VP-AMOUNT < WS-MIN                               00003290
                    OR VP-AMOUNT > WS-MAX                               00003300
                   MOVE 'VP0004' TO VP-RESULT                           00003310
               ELSE                                                     00003320
                   MOVE WS-RATE TO VP-RATE                              00003330
               END-IF END-IF END-IF                                     00003340
             WHEN 022                                                   00003350
               MOVE 867 TO WS-MIN                                       00003360
               MOVE 44124 TO WS-MAX                                     00003370
               MOVE 0.2311 TO WS-RATE                                   00003380
               IF VP-STATE NOT = 'A'                                    00003390
                   MOVE 'VP0002' TO VP-RESULT                           00003400
               ELSE IF VP-CHANNEL NOT = 'D'                             00003410
                   MOVE 'VP0003' TO VP-RESULT                           00003420
               ELSE IF VP-AMOUNT < WS-MIN                               00003430
                    OR VP-AMOUNT > WS-MAX                               00003440
                   MOVE 'VP0004' TO VP-RESULT                           00003450
               ELSE                                                     00003460
                   MOVE WS-RATE TO VP-RATE                              00003470
               END-IF END-IF END-IF                                     00003480
             WHEN 023                                                   00003490
               MOVE 874 TO WS-MIN                                       00003500
               MOVE 44168 TO WS-MAX                                     00003510
               MOVE 0.2322 TO WS-RATE                                   00003520
               IF VP-STATE NOT = 'A'                                    00003530
                   MOVE 'VP0002' TO VP-RESULT                           00003540
               ELSE IF VP-CHANNEL NOT = 'S'                             00003550
                   MOVE 'VP0003' TO VP-RESULT                           00003560
               ELSE IF VP-AMOUNT < WS-MIN                               00003570
                    OR VP-AMOUNT > WS-MAX                               00003580
                   MOVE 'VP0004' TO VP-RESULT                           00003590
               ELSE                                                     00003600
                   MOVE WS-RATE TO VP-RATE                              00003610
               END-IF END-IF END-IF                                     00003620
             WHEN 024                                                   00003630
               MOVE 881 TO WS-MIN                                       00003640
               MOVE 44212 TO WS-MAX                                     00003650
               MOVE 0.2333 TO WS-RATE                                   00003660
               IF VP-STATE NOT = 'A'                                    00003670
                   MOVE 'VP0002' TO VP-RESULT                           00003680
               ELSE IF VP-CHANNEL NOT = 'T'                             00003690
                   MOVE 'VP0003' TO VP-RESULT                           00003700
               ELSE IF VP-AMOUNT < WS-MIN                               00003710
                    OR VP-AMOUNT > WS-MAX                               00003720
                   MOVE 'VP0004' TO VP-RESULT                           00003730
               ELSE                                                     00003740
                   MOVE WS-RATE TO VP-RATE                              00003750
               END-IF END-IF END-IF                                     00003760
             WHEN 025                                                   00003770
               MOVE 888 TO WS-MIN                                       00003780
               MOVE 44256 TO WS-MAX                                     00003790
               MOVE 0.2344 TO WS-RATE                                   00003800
               IF VP-STATE NOT = 'A'                                    00003810
                   MOVE 'VP0002' TO VP-RESULT                           00003820
               ELSE IF VP-CHANNEL NOT = 'D'                             00003830
                   MOVE 'VP0003' TO VP-RESULT                           00003840
               ELSE IF VP-AMOUNT < WS-MIN                               00003850
                    OR VP-AMOUNT > WS-MAX                               00003860
                   MOVE 'VP0004' TO VP-RESULT                           00003870
               ELSE                                                     00003880
                   MOVE WS-RATE TO VP-RATE                              00003890
               END-IF END-IF END-IF                                     00003900
             WHEN 026                                                   00003910
               MOVE 895 TO WS-MIN                                       00003920
               MOVE 44300 TO WS-MAX                                     00003930
               MOVE 0.2355 TO WS-RATE                                   00003940
               IF VP-STATE NOT = 'A'                                    00003950
                   MOVE 'VP0002' TO VP-RESULT                           00003960
               ELSE IF VP-CHANNEL NOT = 'S'                             00003970
                   MOVE 'VP0003' TO VP-RESULT                           00003980
               ELSE IF VP-AMOUNT < WS-MIN                               00003990
                    OR VP-AMOUNT > WS-MAX                               00004000
                   MOVE 'VP0004' TO VP-RESULT                           00004010
               ELSE                                                     00004020
                   MOVE WS-RATE TO VP-RATE                              00004030
               END-IF END-IF END-IF                                     00004040
             WHEN 027                                                   00004050
               MOVE 902 TO WS-MIN                                       00004060
               MOVE 44344 TO WS-MAX                                     00004070
               MOVE 0.2366 TO WS-RATE                                   00004080
               IF VP-STATE NOT = 'A'                                    00004090
                   MOVE 'VP0002' TO VP-RESULT                           00004100
               ELSE IF VP-CHANNEL NOT = 'T'                             00004110
                   MOVE 'VP0003' TO VP-RESULT                           00004120
               ELSE IF VP-AMOUNT < WS-MIN                               00004130
                    OR VP-AMOUNT > WS-MAX                               00004140
                   MOVE 'VP0004' TO VP-RESULT                           00004150
               ELSE                                                     00004160
                   MOVE WS-RATE TO VP-RATE                              00004170
               END-IF END-IF END-IF                                     00004180
             WHEN 028                                                   00004190
               MOVE 909 TO WS-MIN                                       00004200
               MOVE 44388 TO WS-MAX                                     00004210
               MOVE 0.2377 TO WS-RATE                                   00004220
               IF VP-STATE NOT = 'A'                                    00004230
                   MOVE 'VP0002' TO VP-RESULT                           00004240
               ELSE IF VP-CHANNEL NOT = 'D'                             00004250
                   MOVE 'VP0003' TO VP-RESULT                           00004260
               ELSE IF VP-AMOUNT < WS-MIN                               00004270
                    OR VP-AMOUNT > WS-MAX                               00004280
                   MOVE 'VP0004' TO VP-RESULT                           00004290
               ELSE                                                     00004300
                   MOVE WS-RATE TO VP-RATE                              00004310
               END-IF END-IF END-IF                                     00004320
             WHEN 029                                                   00004330
               MOVE 916 TO WS-MIN                                       00004340
               MOVE 44432 TO WS-MAX                                     00004350
               MOVE 0.2388 TO WS-RATE                                   00004360
               IF VP-STATE NOT = 'A'                                    00004370
                   MOVE 'VP0002' TO VP-RESULT                           00004380
               ELSE IF VP-CHANNEL NOT = 'S'                             00004390
                   MOVE 'VP0003' TO VP-RESULT                           00004400
               ELSE IF VP-AMOUNT < WS-MIN                               00004410
                    OR VP-AMOUNT > WS-MAX                               00004420
                   MOVE 'VP0004' TO VP-RESULT                           00004430
               ELSE                                                     00004440
                   MOVE WS-RATE TO VP-RATE                              00004450
               END-IF END-IF END-IF                                     00004460
             WHEN 030                                                   00004470
               MOVE 923 TO WS-MIN                                       00004480
               MOVE 44476 TO WS-MAX                                     00004490
               MOVE 0.2399 TO WS-RATE                                   00004500
               IF VP-STATE NOT = 'A'                                    00004510
                   MOVE 'VP0002' TO VP-RESULT                           00004520
               ELSE IF VP-CHANNEL NOT = 'T'                             00004530
                   MOVE 'VP0003' TO VP-RESULT                           00004540
               ELSE IF VP-AMOUNT < WS-MIN                               00004550
                    OR VP-AMOUNT > WS-MAX                               00004560
                   MOVE 'VP0004' TO VP-RESULT                           00004570
               ELSE                                                     00004580
                   MOVE WS-RATE TO VP-RATE                              00004590
               END-IF END-IF END-IF                                     00004600
             WHEN 031                                                   00004610
               MOVE 930 TO WS-MIN                                       00004620
               MOVE 44520 TO WS-MAX                                     00004630
               MOVE 0.2410 TO WS-RATE                                   00004640
               IF VP-STATE NOT = 'A'                                    00004650
                   MOVE 'VP0002' TO VP-RESULT                           00004660
               ELSE IF VP-CHANNEL NOT = 'D'                             00004670
                   MOVE 'VP0003' TO VP-RESULT                           00004680
               ELSE IF VP-AMOUNT < WS-MIN                               00004690
                    OR VP-AMOUNT > WS-MAX                               00004700
                   MOVE 'VP0004' TO VP-RESULT                           00004710
               ELSE                                                     00004720
                   MOVE WS-RATE TO VP-RATE                              00004730
               END-IF END-IF END-IF                                     00004740
             WHEN OTHER                                                 00004750
               MOVE 'VP0006' TO VP-RESULT                               00004760
           END-EVALUATE.                                                00004770
