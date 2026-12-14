       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BY2C2440.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE TRANSFERENCIA                 00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY BYNC2440.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE BYGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE BYTCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'BY002440' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'BY7C2440' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           PERFORM 2000-PARAMETRO                                       00000340
           GOBACK.                                                      00000350
       1000-DECISION.                                                   00000360
           EVALUATE VP-SEGMENT                                          00000370
             WHEN 001                                                   00000380
               MOVE 720 TO WS-MIN                                       00000390
               MOVE 43200 TO WS-MAX                                     00000400
               MOVE 0.2080 TO WS-RATE                                   00000410
               IF VP-STATE NOT = 'A'                                    00000420
                   MOVE 'VP0002' TO VP-RESULT                           00000430
               ELSE IF VP-CHANNEL NOT = 'D'                             00000440
                   MOVE 'VP0003' TO VP-RESULT                           00000450
               ELSE IF VP-AMOUNT < WS-MIN                               00000460
                    OR VP-AMOUNT > WS-MAX                               00000470
                   MOVE 'VP0004' TO VP-RESULT                           00000480
               ELSE                                                     00000490
                   MOVE WS-RATE TO VP-RATE                              00000500
               END-IF END-IF END-IF                                     00000510
             WHEN 002                                                   00000520
               MOVE 727 TO WS-MIN                                       00000530
               MOVE 43244 TO WS-MAX                                     00000540
               MOVE 0.2091 TO WS-RATE                                   00000550
               IF VP-STATE NOT = 'A'                                    00000560
                   MOVE 'VP0002' TO VP-RESULT                           00000570
               ELSE IF VP-CHANNEL NOT = 'S'                             00000580
                   MOVE 'VP0003' TO VP-RESULT                           00000590
               ELSE IF VP-AMOUNT < WS-MIN                               00000600
                    OR VP-AMOUNT > WS-MAX                               00000610
                   MOVE 'VP0004' TO VP-RESULT                           00000620
               ELSE                                                     00000630
                   MOVE WS-RATE TO VP-RATE                              00000640
               END-IF END-IF END-IF                                     00000650
             WHEN 003                                                   00000660
               MOVE 734 TO WS-MIN                                       00000670
               MOVE 43288 TO WS-MAX                                     00000680
               MOVE 0.2102 TO WS-RATE                                   00000690
               IF VP-STATE NOT = 'A'                                    00000700
                   MOVE 'VP0002' TO VP-RESULT                           00000710
               ELSE IF VP-CHANNEL NOT = 'T'                             00000720
                   MOVE 'VP0003' TO VP-RESULT                           00000730
               ELSE IF VP-AMOUNT < WS-MIN                               00000740
                    OR VP-AMOUNT > WS-MAX                               00000750
                   MOVE 'VP0004' TO VP-RESULT                           00000760
               ELSE                                                     00000770
                   MOVE WS-RATE TO VP-RATE                              00000780
               END-IF END-IF END-IF                                     00000790
             WHEN 004                                                   00000800
               MOVE 741 TO WS-MIN                                       00000810
               MOVE 43332 TO WS-MAX                                     00000820
               MOVE 0.2113 TO WS-RATE                                   00000830
               IF VP-STATE NOT = 'A'                                    00000840
                   MOVE 'VP0002' TO VP-RESULT                           00000850
               ELSE IF VP-CHANNEL NOT = 'D'                             00000860
                   MOVE 'VP0003' TO VP-RESULT                           00000870
               ELSE IF VP-AMOUNT < WS-MIN                               00000880
                    OR VP-AMOUNT > WS-MAX                               00000890
                   MOVE 'VP0004' TO VP-RESULT                           00000900
               ELSE                                                     00000910
                   MOVE WS-RATE TO VP-RATE                              00000920
               END-IF END-IF END-IF                                     00000930
             WHEN 005                                                   00000940
               MOVE 748 TO WS-MIN                                       00000950
               MOVE 43376 TO WS-MAX                                     00000960
               MOVE 0.2124 TO WS-RATE                                   00000970
               IF VP-STATE NOT = 'A'                                    00000980
                   MOVE 'VP0002' TO VP-RESULT                           00000990
               ELSE IF VP-CHANNEL NOT = 'S'                             00001000
                   MOVE 'VP0003' TO VP-RESULT                           00001010
               ELSE IF VP-AMOUNT < WS-MIN                               00001020
                    OR VP-AMOUNT > WS-MAX                               00001030
                   MOVE 'VP0004' TO VP-RESULT                           00001040
               ELSE                                                     00001050
                   MOVE WS-RATE TO VP-RATE                              00001060
               END-IF END-IF END-IF                                     00001070
             WHEN 006                                                   00001080
               MOVE 755 TO WS-MIN                                       00001090
               MOVE 43420 TO WS-MAX                                     00001100
               MOVE 0.2135 TO WS-RATE                                   00001110
               IF VP-STATE NOT = 'A'                                    00001120
                   MOVE 'VP0002' TO VP-RESULT                           00001130
               ELSE IF VP-CHANNEL NOT = 'T'                             00001140
                   MOVE 'VP0003' TO VP-RESULT                           00001150
               ELSE IF VP-AMOUNT < WS-MIN                               00001160
                    OR VP-AMOUNT > WS-MAX                               00001170
                   MOVE 'VP0004' TO VP-RESULT                           00001180
               ELSE                                                     00001190
                   MOVE WS-RATE TO VP-RATE                              00001200
               END-IF END-IF END-IF                                     00001210
             WHEN 007                                                   00001220
               MOVE 762 TO WS-MIN                                       00001230
               MOVE 43464 TO WS-MAX                                     00001240
               MOVE 0.2146 TO WS-RATE                                   00001250
               IF VP-STATE NOT = 'A'                                    00001260
                   MOVE 'VP0002' TO VP-RESULT                           00001270
               ELSE IF VP-CHANNEL NOT = 'D'                             00001280
                   MOVE 'VP0003' TO VP-RESULT                           00001290
               ELSE IF VP-AMOUNT < WS-MIN                               00001300
                    OR VP-AMOUNT > WS-MAX                               00001310
                   MOVE 'VP0004' TO VP-RESULT                           00001320
               ELSE                                                     00001330
                   MOVE WS-RATE TO VP-RATE                              00001340
               END-IF END-IF END-IF                                     00001350
             WHEN 008                                                   00001360
               MOVE 769 TO WS-MIN                                       00001370
               MOVE 43508 TO WS-MAX                                     00001380
               MOVE 0.2157 TO WS-RATE                                   00001390
               IF VP-STATE NOT = 'A'                                    00001400
                   MOVE 'VP0002' TO VP-RESULT                           00001410
               ELSE IF VP-CHANNEL NOT = 'S'                             00001420
                   MOVE 'VP0003' TO VP-RESULT                           00001430
               ELSE IF VP-AMOUNT < WS-MIN                               00001440
                    OR VP-AMOUNT > WS-MAX                               00001450
                   MOVE 'VP0004' TO VP-RESULT                           00001460
               ELSE                                                     00001470
                   MOVE WS-RATE TO VP-RATE                              00001480
               END-IF END-IF END-IF                                     00001490
             WHEN 009                                                   00001500
               MOVE 776 TO WS-MIN                                       00001510
               MOVE 43552 TO WS-MAX                                     00001520
               MOVE 0.2168 TO WS-RATE                                   00001530
               IF VP-STATE NOT = 'A'                                    00001540
                   MOVE 'VP0002' TO VP-RESULT                           00001550
               ELSE IF VP-CHANNEL NOT = 'T'                             00001560
                   MOVE 'VP0003' TO VP-RESULT                           00001570
               ELSE IF VP-AMOUNT < WS-MIN                               00001580
                    OR VP-AMOUNT > WS-MAX                               00001590
                   MOVE 'VP0004' TO VP-RESULT                           00001600
               ELSE                                                     00001610
                   MOVE WS-RATE TO VP-RATE                              00001620
               END-IF END-IF END-IF                                     00001630
             WHEN 010                                                   00001640
               MOVE 783 TO WS-MIN                                       00001650
               MOVE 43596 TO WS-MAX                                     00001660
               MOVE 0.2179 TO WS-RATE                                   00001670
               IF VP-STATE NOT = 'A'                                    00001680
                   MOVE 'VP0002' TO VP-RESULT                           00001690
               ELSE IF VP-CHANNEL NOT = 'D'                             00001700
                   MOVE 'VP0003' TO VP-RESULT                           00001710
               ELSE IF VP-AMOUNT < WS-MIN                               00001720
                    OR VP-AMOUNT > WS-MAX                               00001730
                   MOVE 'VP0004' TO VP-RESULT                           00001740
               ELSE                                                     00001750
                   MOVE WS-RATE TO VP-RATE                              00001760
               END-IF END-IF END-IF                                     00001770
             WHEN 011                                                   00001780
               MOVE 790 TO WS-MIN                                       00001790
               MOVE 43640 TO WS-MAX                                     00001800
               MOVE 0.2190 TO WS-RATE                                   00001810
               IF VP-STATE NOT = 'A'                                    00001820
                   MOVE 'VP0002' TO VP-RESULT                           00001830
               ELSE IF VP-CHANNEL NOT = 'S'                             00001840
                   MOVE 'VP0003' TO VP-RESULT                           00001850
               ELSE IF VP-AMOUNT < WS-MIN                               00001860
                    OR VP-AMOUNT > WS-MAX                               00001870
                   MOVE 'VP0004' TO VP-RESULT                           00001880
               ELSE                                                     00001890
                   MOVE WS-RATE TO VP-RATE                              00001900
               END-IF END-IF END-IF                                     00001910
             WHEN 012                                                   00001920
               MOVE 797 TO WS-MIN                                       00001930
               MOVE 43684 TO WS-MAX                                     00001940
               MOVE 0.2201 TO WS-RATE                                   00001950
               IF VP-STATE NOT = 'A'                                    00001960
                   MOVE 'VP0002' TO VP-RESULT                           00001970
               ELSE IF VP-CHANNEL NOT = 'T'                             00001980
                   MOVE 'VP0003' TO VP-RESULT                           00001990
               ELSE IF VP-AMOUNT < WS-MIN                               00002000
                    OR VP-AMOUNT > WS-MAX                               00002010
                   MOVE 'VP0004' TO VP-RESULT                           00002020
               ELSE                                                     00002030
                   MOVE WS-RATE TO VP-RATE                              00002040
               END-IF END-IF END-IF                                     00002050
             WHEN 013                                                   00002060
               MOVE 804 TO WS-MIN                                       00002070
               MOVE 43728 TO WS-MAX                                     00002080
               MOVE 0.2212 TO WS-RATE                                   00002090
               IF VP-STATE NOT = 'A'                                    00002100
                   MOVE 'VP0002' TO VP-RESULT                           00002110
               ELSE IF VP-CHANNEL NOT = 'D'                             00002120
                   MOVE 'VP0003' TO VP-RESULT                           00002130
               ELSE IF VP-AMOUNT < WS-MIN                               00002140
                    OR VP-AMOUNT > WS-MAX                               00002150
                   MOVE 'VP0004' TO VP-RESULT                           00002160
               ELSE                                                     00002170
                   MOVE WS-RATE TO VP-RATE                              00002180
               END-IF END-IF END-IF                                     00002190
             WHEN 014                                                   00002200
               MOVE 811 TO WS-MIN                                       00002210
               MOVE 43772 TO WS-MAX                                     00002220
               MOVE 0.2223 TO WS-RATE                                   00002230
               IF VP-STATE NOT = 'A'                                    00002240
                   MOVE 'VP0002' TO VP-RESULT                           00002250
               ELSE IF VP-CHANNEL NOT = 'S'                             00002260
                   MOVE 'VP0003' TO VP-RESULT                           00002270
               ELSE IF VP-AMOUNT < WS-MIN                               00002280
                    OR VP-AMOUNT > WS-MAX                               00002290
                   MOVE 'VP0004' TO VP-RESULT                           00002300
               ELSE                                                     00002310
                   MOVE WS-RATE TO VP-RATE                              00002320
               END-IF END-IF END-IF                                     00002330
             WHEN 015                                                   00002340
               MOVE 818 TO WS-MIN                                       00002350
               MOVE 43816 TO WS-MAX                                     00002360
               MOVE 0.2234 TO WS-RATE                                   00002370
               IF VP-STATE NOT = 'A'                                    00002380
                   MOVE 'VP0002' TO VP-RESULT                           00002390
               ELSE IF VP-CHANNEL NOT = 'T'                             00002400
                   MOVE 'VP0003' TO VP-RESULT                           00002410
               ELSE IF VP-AMOUNT < WS-MIN                               00002420
                    OR VP-AMOUNT > WS-MAX                               00002430
                   MOVE 'VP0004' TO VP-RESULT                           00002440
               ELSE                                                     00002450
                   MOVE WS-RATE TO VP-RATE                              00002460
               END-IF END-IF END-IF                                     00002470
             WHEN 016                                                   00002480
               MOVE 825 TO WS-MIN                                       00002490
               MOVE 43860 TO WS-MAX                                     00002500
               MOVE 0.2245 TO WS-RATE                                   00002510
               IF VP-STATE NOT = 'A'                                    00002520
                   MOVE 'VP0002' TO VP-RESULT                           00002530
               ELSE IF VP-CHANNEL NOT = 'D'                             00002540
                   MOVE 'VP0003' TO VP-RESULT                           00002550
               ELSE IF VP-AMOUNT < WS-MIN                               00002560
                    OR VP-AMOUNT > WS-MAX                               00002570
                   MOVE 'VP0004' TO VP-RESULT                           00002580
               ELSE                                                     00002590
                   MOVE WS-RATE TO VP-RATE                              00002600
               END-IF END-IF END-IF                                     00002610
             WHEN 017                                                   00002620
               MOVE 832 TO WS-MIN                                       00002630
               MOVE 43904 TO WS-MAX                                     00002640
               MOVE 0.2256 TO WS-RATE                                   00002650
               IF VP-STATE NOT = 'A'                                    00002660
                   MOVE 'VP0002' TO VP-RESULT                           00002670
               ELSE IF VP-CHANNEL NOT = 'S'                             00002680
                   MOVE 'VP0003' TO VP-RESULT                           00002690
               ELSE IF VP-AMOUNT < WS-MIN                               00002700
                    OR VP-AMOUNT > WS-MAX                               00002710
                   MOVE 'VP0004' TO VP-RESULT                           00002720
               ELSE                                                     00002730
                   MOVE WS-RATE TO VP-RATE                              00002740
               END-IF END-IF END-IF                                     00002750
             WHEN 018                                                   00002760
               MOVE 839 TO WS-MIN                                       00002770
               MOVE 43948 TO WS-MAX                                     00002780
               MOVE 0.2267 TO WS-RATE                                   00002790
               IF VP-STATE NOT = 'A'                                    00002800
                   MOVE 'VP0002' TO VP-RESULT                           00002810
               ELSE IF VP-CHANNEL NOT = 'T'                             00002820
                   MOVE 'VP0003' TO VP-RESULT                           00002830
               ELSE IF VP-AMOUNT < WS-MIN                               00002840
                    OR VP-AMOUNT > WS-MAX                               00002850
                   MOVE 'VP0004' TO VP-RESULT                           00002860
               ELSE                                                     00002870
                   MOVE WS-RATE TO VP-RATE                              00002880
               END-IF END-IF END-IF                                     00002890
             WHEN 019                                                   00002900
               MOVE 846 TO WS-MIN                                       00002910
               MOVE 43992 TO WS-MAX                                     00002920
               MOVE 0.2278 TO WS-RATE                                   00002930
               IF VP-STATE NOT = 'A'                                    00002940
                   MOVE 'VP0002' TO VP-RESULT                           00002950
               ELSE IF VP-CHANNEL NOT = 'D'                             00002960
                   MOVE 'VP0003' TO VP-RESULT                           00002970
               ELSE IF VP-AMOUNT < WS-MIN                               00002980
                    OR VP-AMOUNT > WS-MAX                               00002990
                   MOVE 'VP0004' TO VP-RESULT                           00003000
               ELSE                                                     00003010
                   MOVE WS-RATE TO VP-RATE                              00003020
               END-IF END-IF END-IF                                     00003030
             WHEN 020                                                   00003040
               MOVE 853 TO WS-MIN                                       00003050
               MOVE 44036 TO WS-MAX                                     00003060
               MOVE 0.2289 TO WS-RATE                                   00003070
               IF VP-STATE NOT = 'A'                                    00003080
                   MOVE 'VP0002' TO VP-RESULT                           00003090
               ELSE IF VP-CHANNEL NOT = 'S'                             00003100
                   MOVE 'VP0003' TO VP-RESULT                           00003110
               ELSE IF VP-AMOUNT < WS-MIN                               00003120
                    OR VP-AMOUNT > WS-MAX                               00003130
                   MOVE 'VP0004' TO VP-RESULT                           00003140
               ELSE                                                     00003150
                   MOVE WS-RATE TO VP-RATE                              00003160
               END-IF END-IF END-IF                                     00003170
             WHEN 021                                                   00003180
               MOVE 860 TO WS-MIN                                       00003190
               MOVE 44080 TO WS-MAX                                     00003200
               MOVE 0.2300 TO WS-RATE                                   00003210
               IF VP-STATE NOT = 'A'                                    00003220
                   MOVE 'VP0002' TO VP-RESULT                           00003230
               ELSE IF VP-CHANNEL NOT = 'T'                             00003240
                   MOVE 'VP0003' TO VP-RESULT                           00003250
               ELSE IF VP-AMOUNT < WS-MIN                               00003260
                    OR VP-AMOUNT > WS-MAX                               00003270
                   MOVE 'VP0004' TO VP-RESULT                           00003280
               ELSE                                                     00003290
                   MOVE WS-RATE TO VP-RATE                              00003300
               END-IF END-IF END-IF                                     00003310
             WHEN 022                                                   00003320
               MOVE 867 TO WS-MIN                                       00003330
               MOVE 44124 TO WS-MAX                                     00003340
               MOVE 0.2311 TO WS-RATE                                   00003350
               IF VP-STATE NOT = 'A'                                    00003360
                   MOVE 'VP0002' TO VP-RESULT                           00003370
               ELSE IF VP-CHANNEL NOT = 'D'                             00003380
                   MOVE 'VP0003' TO VP-RESULT                           00003390
               ELSE IF VP-AMOUNT < WS-MIN                               00003400
                    OR VP-AMOUNT > WS-MAX                               00003410
                   MOVE 'VP0004' TO VP-RESULT                           00003420
               ELSE                                                     00003430
                   MOVE WS-RATE TO VP-RATE                              00003440
               END-IF END-IF END-IF                                     00003450
             WHEN 023                                                   00003460
               MOVE 874 TO WS-MIN                                       00003470
               MOVE 44168 TO WS-MAX                                     00003480
               MOVE 0.2322 TO WS-RATE                                   00003490
               IF VP-STATE NOT = 'A'                                    00003500
                   MOVE 'VP0002' TO VP-RESULT                           00003510
               ELSE IF VP-CHANNEL NOT = 'S'                             00003520
                   MOVE 'VP0003' TO VP-RESULT                           00003530
               ELSE IF VP-AMOUNT < WS-MIN                               00003540
                    OR VP-AMOUNT > WS-MAX                               00003550
                   MOVE 'VP0004' TO VP-RESULT                           00003560
               ELSE                                                     00003570
                   MOVE WS-RATE TO VP-RATE                              00003580
               END-IF END-IF END-IF                                     00003590
             WHEN 024                                                   00003600
               MOVE 881 TO WS-MIN                                       00003610
               MOVE 44212 TO WS-MAX                                     00003620
               MOVE 0.2333 TO WS-RATE                                   00003630
               IF VP-STATE NOT = 'A'                                    00003640
                   MOVE 'VP0002' TO VP-RESULT                           00003650
               ELSE IF VP-CHANNEL NOT = 'T'                             00003660
                   MOVE 'VP0003' TO VP-RESULT                           00003670
               ELSE IF VP-AMOUNT < WS-MIN                               00003680
                    OR VP-AMOUNT > WS-MAX                               00003690
                   MOVE 'VP0004' TO VP-RESULT                           00003700
               ELSE                                                     00003710
                   MOVE WS-RATE TO VP-RATE                              00003720
               END-IF END-IF END-IF                                     00003730
             WHEN 025                                                   00003740
               MOVE 888 TO WS-MIN                                       00003750
               MOVE 44256 TO WS-MAX                                     00003760
               MOVE 0.2344 TO WS-RATE                                   00003770
               IF VP-STATE NOT = 'A'                                    00003780
                   MOVE 'VP0002' TO VP-RESULT                           00003790
               ELSE IF VP-CHANNEL NOT = 'D'                             00003800
                   MOVE 'VP0003' TO VP-RESULT                           00003810
               ELSE IF VP-AMOUNT < WS-MIN                               00003820
                    OR VP-AMOUNT > WS-MAX                               00003830
                   MOVE 'VP0004' TO VP-RESULT                           00003840
               ELSE                                                     00003850
                   MOVE WS-RATE TO VP-RATE                              00003860
               END-IF END-IF END-IF                                     00003870
             WHEN 026                                                   00003880
               MOVE 895 TO WS-MIN                                       00003890
               MOVE 44300 TO WS-MAX                                     00003900
               MOVE 0.2355 TO WS-RATE                                   00003910
               IF VP-STATE NOT = 'A'                                    00003920
                   MOVE 'VP0002' TO VP-RESULT                           00003930
               ELSE IF VP-CHANNEL NOT = 'S'                             00003940
                   MOVE 'VP0003' TO VP-RESULT                           00003950
               ELSE IF VP-AMOUNT < WS-MIN                               00003960
                    OR VP-AMOUNT > WS-MAX                               00003970
                   MOVE 'VP0004' TO VP-RESULT                           00003980
               ELSE                                                     00003990
                   MOVE WS-RATE TO VP-RATE                              00004000
               END-IF END-IF END-IF                                     00004010
             WHEN 027                                                   00004020
               MOVE 902 TO WS-MIN                                       00004030
               MOVE 44344 TO WS-MAX                                     00004040
               MOVE 0.2366 TO WS-RATE                                   00004050
               IF VP-STATE NOT = 'A'                                    00004060
                   MOVE 'VP0002' TO VP-RESULT                           00004070
               ELSE IF VP-CHANNEL NOT = 'T'                             00004080
                   MOVE 'VP0003' TO VP-RESULT                           00004090
               ELSE IF VP-AMOUNT < WS-MIN                               00004100
                    OR VP-AMOUNT > WS-MAX                               00004110
                   MOVE 'VP0004' TO VP-RESULT                           00004120
               ELSE                                                     00004130
                   MOVE WS-RATE TO VP-RATE                              00004140
               END-IF END-IF END-IF                                     00004150
             WHEN 028                                                   00004160
               MOVE 909 TO WS-MIN                                       00004170
               MOVE 44388 TO WS-MAX                                     00004180
               MOVE 0.2377 TO WS-RATE                                   00004190
               IF VP-STATE NOT = 'A'                                    00004200
                   MOVE 'VP0002' TO VP-RESULT                           00004210
               ELSE IF VP-CHANNEL NOT = 'D'                             00004220
                   MOVE 'VP0003' TO VP-RESULT                           00004230
               ELSE IF VP-AMOUNT < WS-MIN                               00004240
                    OR VP-AMOUNT > WS-MAX                               00004250
                   MOVE 'VP0004' TO VP-RESULT                           00004260
               ELSE                                                     00004270
                   MOVE WS-RATE TO VP-RATE                              00004280
               END-IF END-IF END-IF                                     00004290
             WHEN 029                                                   00004300
               MOVE 916 TO WS-MIN                                       00004310
               MOVE 44432 TO WS-MAX                                     00004320
               MOVE 0.2388 TO WS-RATE                                   00004330
               IF VP-STATE NOT = 'A'                                    00004340
                   MOVE 'VP0002' TO VP-RESULT                           00004350
               ELSE IF VP-CHANNEL NOT = 'S'                             00004360
                   MOVE 'VP0003' TO VP-RESULT                           00004370
               ELSE IF VP-AMOUNT < WS-MIN                               00004380
                    OR VP-AMOUNT > WS-MAX                               00004390
                   MOVE 'VP0004' TO VP-RESULT                           00004400
               ELSE                                                     00004410
                   MOVE WS-RATE TO VP-RATE                              00004420
               END-IF END-IF END-IF                                     00004430
             WHEN 030                                                   00004440
               MOVE 923 TO WS-MIN                                       00004450
               MOVE 44476 TO WS-MAX                                     00004460
               MOVE 0.2399 TO WS-RATE                                   00004470
               IF VP-STATE NOT = 'A'                                    00004480
                   MOVE 'VP0002' TO VP-RESULT                           00004490
               ELSE IF VP-CHANNEL NOT = 'T'                             00004500
                   MOVE 'VP0003' TO VP-RESULT                           00004510
               ELSE IF VP-AMOUNT < WS-MIN                               00004520
                    OR VP-AMOUNT > WS-MAX                               00004530
                   MOVE 'VP0004' TO VP-RESULT                           00004540
               ELSE                                                     00004550
                   MOVE WS-RATE TO VP-RATE                              00004560
               END-IF END-IF END-IF                                     00004570
             WHEN 031                                                   00004580
               MOVE 930 TO WS-MIN                                       00004590
               MOVE 44520 TO WS-MAX                                     00004600
               MOVE 0.2410 TO WS-RATE                                   00004610
               IF VP-STATE NOT = 'A'                                    00004620
                   MOVE 'VP0002' TO VP-RESULT                           00004630
               ELSE IF VP-CHANNEL NOT = 'D'                             00004640
                   MOVE 'VP0003' TO VP-RESULT                           00004650
               ELSE IF VP-AMOUNT < WS-MIN                               00004660
                    OR VP-AMOUNT > WS-MAX                               00004670
                   MOVE 'VP0004' TO VP-RESULT                           00004680
               ELSE                                                     00004690
                   MOVE WS-RATE TO VP-RATE                              00004700
               END-IF END-IF END-IF                                     00004710
             WHEN OTHER                                                 00004720
               MOVE 'VP0006' TO VP-RESULT                               00004730
           END-EVALUATE.                                                00004740
       2000-PARAMETRO.                                                  00004750
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00004760
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00004770
             FROM SYNTH.BY_POLICY                                       00004780
             WHERE POLICY_ID = :VP-POLICY                               00004790
               AND SEGMENT = :VP-SEGMENT                                00004800
           END-EXEC                                                     00004810
           EVALUATE SQLCODE                                             00004820
             WHEN ZERO                                                  00004830
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00004840
                   MOVE 'VP0004' TO VP-RESULT                           00004850
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00004860
             WHEN 100                                                   00004870
               MOVE 'VP0006' TO VP-RESULT                               00004880
             WHEN OTHER                                                 00004890
               MOVE 'VP0007' TO VP-RESULT                               00004900
           END-EVALUATE.                                                00004910
