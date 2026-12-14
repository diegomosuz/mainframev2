       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. B14C2304.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE ARCHIVO                       00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY B1NC2304.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE B1GTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE B1TCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'B1002304' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000310
           CALL 'B19C2304' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000330
           CALL 'BA4C0900' USING DFHCOMMAREA                            00000340
           IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF            00000350
           PERFORM 2000-PARAMETRO                                       00000360
       9000-FIN.                                                        00000370
           GOBACK.                                                      00000380
       1000-DECISION.                                                   00000390
           EVALUATE VP-SEGMENT                                          00000400
             WHEN 001                                                   00000410
               MOVE 952 TO WS-MIN                                       00000420
               MOVE 41120 TO WS-MAX                                     00000430
               MOVE 0.1128 TO WS-RATE                                   00000440
               IF VP-STATE NOT = 'A'                                    00000450
                   MOVE 'VP0002' TO VP-RESULT                           00000460
               ELSE IF VP-CHANNEL NOT = 'T'                             00000470
                   MOVE 'VP0003' TO VP-RESULT                           00000480
               ELSE IF VP-AMOUNT < WS-MIN                               00000490
                    OR VP-AMOUNT > WS-MAX                               00000500
                   MOVE 'VP0004' TO VP-RESULT                           00000510
               ELSE                                                     00000520
                   MOVE WS-RATE TO VP-RATE                              00000530
               END-IF END-IF END-IF                                     00000540
             WHEN 002                                                   00000550
               MOVE 959 TO WS-MIN                                       00000560
               MOVE 41164 TO WS-MAX                                     00000570
               MOVE 0.1139 TO WS-RATE                                   00000580
               IF VP-STATE NOT = 'A'                                    00000590
                   MOVE 'VP0002' TO VP-RESULT                           00000600
               ELSE IF VP-CHANNEL NOT = 'D'                             00000610
                   MOVE 'VP0003' TO VP-RESULT                           00000620
               ELSE IF VP-AMOUNT < WS-MIN                               00000630
                    OR VP-AMOUNT > WS-MAX                               00000640
                   MOVE 'VP0004' TO VP-RESULT                           00000650
               ELSE                                                     00000660
                   MOVE WS-RATE TO VP-RATE                              00000670
               END-IF END-IF END-IF                                     00000680
             WHEN 003                                                   00000690
               MOVE 966 TO WS-MIN                                       00000700
               MOVE 41208 TO WS-MAX                                     00000710
               MOVE 0.1150 TO WS-RATE                                   00000720
               IF VP-STATE NOT = 'A'                                    00000730
                   MOVE 'VP0002' TO VP-RESULT                           00000740
               ELSE IF VP-CHANNEL NOT = 'S'                             00000750
                   MOVE 'VP0003' TO VP-RESULT                           00000760
               ELSE IF VP-AMOUNT < WS-MIN                               00000770
                    OR VP-AMOUNT > WS-MAX                               00000780
                   MOVE 'VP0004' TO VP-RESULT                           00000790
               ELSE                                                     00000800
                   MOVE WS-RATE TO VP-RATE                              00000810
               END-IF END-IF END-IF                                     00000820
             WHEN 004                                                   00000830
               MOVE 973 TO WS-MIN                                       00000840
               MOVE 41252 TO WS-MAX                                     00000850
               MOVE 0.1161 TO WS-RATE                                   00000860
               IF VP-STATE NOT = 'A'                                    00000870
                   MOVE 'VP0002' TO VP-RESULT                           00000880
               ELSE IF VP-CHANNEL NOT = 'T'                             00000890
                   MOVE 'VP0003' TO VP-RESULT                           00000900
               ELSE IF VP-AMOUNT < WS-MIN                               00000910
                    OR VP-AMOUNT > WS-MAX                               00000920
                   MOVE 'VP0004' TO VP-RESULT                           00000930
               ELSE                                                     00000940
                   MOVE WS-RATE TO VP-RATE                              00000950
               END-IF END-IF END-IF                                     00000960
             WHEN 005                                                   00000970
               MOVE 980 TO WS-MIN                                       00000980
               MOVE 41296 TO WS-MAX                                     00000990
               MOVE 0.1172 TO WS-RATE                                   00001000
               IF VP-STATE NOT = 'A'                                    00001010
                   MOVE 'VP0002' TO VP-RESULT                           00001020
               ELSE IF VP-CHANNEL NOT = 'D'                             00001030
                   MOVE 'VP0003' TO VP-RESULT                           00001040
               ELSE IF VP-AMOUNT < WS-MIN                               00001050
                    OR VP-AMOUNT > WS-MAX                               00001060
                   MOVE 'VP0004' TO VP-RESULT                           00001070
               ELSE                                                     00001080
                   MOVE WS-RATE TO VP-RATE                              00001090
               END-IF END-IF END-IF                                     00001100
             WHEN 006                                                   00001110
               MOVE 987 TO WS-MIN                                       00001120
               MOVE 41340 TO WS-MAX                                     00001130
               MOVE 0.1183 TO WS-RATE                                   00001140
               IF VP-STATE NOT = 'A'                                    00001150
                   MOVE 'VP0002' TO VP-RESULT                           00001160
               ELSE IF VP-CHANNEL NOT = 'S'                             00001170
                   MOVE 'VP0003' TO VP-RESULT                           00001180
               ELSE IF VP-AMOUNT < WS-MIN                               00001190
                    OR VP-AMOUNT > WS-MAX                               00001200
                   MOVE 'VP0004' TO VP-RESULT                           00001210
               ELSE                                                     00001220
                   MOVE WS-RATE TO VP-RATE                              00001230
               END-IF END-IF END-IF                                     00001240
             WHEN 007                                                   00001250
               MOVE 994 TO WS-MIN                                       00001260
               MOVE 41384 TO WS-MAX                                     00001270
               MOVE 0.1194 TO WS-RATE                                   00001280
               IF VP-STATE NOT = 'A'                                    00001290
                   MOVE 'VP0002' TO VP-RESULT                           00001300
               ELSE IF VP-CHANNEL NOT = 'T'                             00001310
                   MOVE 'VP0003' TO VP-RESULT                           00001320
               ELSE IF VP-AMOUNT < WS-MIN                               00001330
                    OR VP-AMOUNT > WS-MAX                               00001340
                   MOVE 'VP0004' TO VP-RESULT                           00001350
               ELSE                                                     00001360
                   MOVE WS-RATE TO VP-RATE                              00001370
               END-IF END-IF END-IF                                     00001380
             WHEN 008                                                   00001390
               MOVE 1 TO WS-MIN                                         00001400
               MOVE 40428 TO WS-MAX                                     00001410
               MOVE 0.1205 TO WS-RATE                                   00001420
               IF VP-STATE NOT = 'A'                                    00001430
                   MOVE 'VP0002' TO VP-RESULT                           00001440
               ELSE IF VP-CHANNEL NOT = 'D'                             00001450
                   MOVE 'VP0003' TO VP-RESULT                           00001460
               ELSE IF VP-AMOUNT < WS-MIN                               00001470
                    OR VP-AMOUNT > WS-MAX                               00001480
                   MOVE 'VP0004' TO VP-RESULT                           00001490
               ELSE                                                     00001500
                   MOVE WS-RATE TO VP-RATE                              00001510
               END-IF END-IF END-IF                                     00001520
             WHEN 009                                                   00001530
               MOVE 8 TO WS-MIN                                         00001540
               MOVE 40472 TO WS-MAX                                     00001550
               MOVE 0.1216 TO WS-RATE                                   00001560
               IF VP-STATE NOT = 'A'                                    00001570
                   MOVE 'VP0002' TO VP-RESULT                           00001580
               ELSE IF VP-CHANNEL NOT = 'S'                             00001590
                   MOVE 'VP0003' TO VP-RESULT                           00001600
               ELSE IF VP-AMOUNT < WS-MIN                               00001610
                    OR VP-AMOUNT > WS-MAX                               00001620
                   MOVE 'VP0004' TO VP-RESULT                           00001630
               ELSE                                                     00001640
                   MOVE WS-RATE TO VP-RATE                              00001650
               END-IF END-IF END-IF                                     00001660
             WHEN 010                                                   00001670
               MOVE 15 TO WS-MIN                                        00001680
               MOVE 40516 TO WS-MAX                                     00001690
               MOVE 0.1227 TO WS-RATE                                   00001700
               IF VP-STATE NOT = 'A'                                    00001710
                   MOVE 'VP0002' TO VP-RESULT                           00001720
               ELSE IF VP-CHANNEL NOT = 'T'                             00001730
                   MOVE 'VP0003' TO VP-RESULT                           00001740
               ELSE IF VP-AMOUNT < WS-MIN                               00001750
                    OR VP-AMOUNT > WS-MAX                               00001760
                   MOVE 'VP0004' TO VP-RESULT                           00001770
               ELSE                                                     00001780
                   MOVE WS-RATE TO VP-RATE                              00001790
               END-IF END-IF END-IF                                     00001800
             WHEN 011                                                   00001810
               MOVE 22 TO WS-MIN                                        00001820
               MOVE 40560 TO WS-MAX                                     00001830
               MOVE 0.1238 TO WS-RATE                                   00001840
               IF VP-STATE NOT = 'A'                                    00001850
                   MOVE 'VP0002' TO VP-RESULT                           00001860
               ELSE IF VP-CHANNEL NOT = 'D'                             00001870
                   MOVE 'VP0003' TO VP-RESULT                           00001880
               ELSE IF VP-AMOUNT < WS-MIN                               00001890
                    OR VP-AMOUNT > WS-MAX                               00001900
                   MOVE 'VP0004' TO VP-RESULT                           00001910
               ELSE                                                     00001920
                   MOVE WS-RATE TO VP-RATE                              00001930
               END-IF END-IF END-IF                                     00001940
             WHEN 012                                                   00001950
               MOVE 29 TO WS-MIN                                        00001960
               MOVE 40604 TO WS-MAX                                     00001970
               MOVE 0.1249 TO WS-RATE                                   00001980
               IF VP-STATE NOT = 'A'                                    00001990
                   MOVE 'VP0002' TO VP-RESULT                           00002000
               ELSE IF VP-CHANNEL NOT = 'S'                             00002010
                   MOVE 'VP0003' TO VP-RESULT                           00002020
               ELSE IF VP-AMOUNT < WS-MIN                               00002030
                    OR VP-AMOUNT > WS-MAX                               00002040
                   MOVE 'VP0004' TO VP-RESULT                           00002050
               ELSE                                                     00002060
                   MOVE WS-RATE TO VP-RATE                              00002070
               END-IF END-IF END-IF                                     00002080
             WHEN 013                                                   00002090
               MOVE 36 TO WS-MIN                                        00002100
               MOVE 40648 TO WS-MAX                                     00002110
               MOVE 0.1260 TO WS-RATE                                   00002120
               IF VP-STATE NOT = 'A'                                    00002130
                   MOVE 'VP0002' TO VP-RESULT                           00002140
               ELSE IF VP-CHANNEL NOT = 'T'                             00002150
                   MOVE 'VP0003' TO VP-RESULT                           00002160
               ELSE IF VP-AMOUNT < WS-MIN                               00002170
                    OR VP-AMOUNT > WS-MAX                               00002180
                   MOVE 'VP0004' TO VP-RESULT                           00002190
               ELSE                                                     00002200
                   MOVE WS-RATE TO VP-RATE                              00002210
               END-IF END-IF END-IF                                     00002220
             WHEN 014                                                   00002230
               MOVE 43 TO WS-MIN                                        00002240
               MOVE 40692 TO WS-MAX                                     00002250
               MOVE 0.1271 TO WS-RATE                                   00002260
               IF VP-STATE NOT = 'A'                                    00002270
                   MOVE 'VP0002' TO VP-RESULT                           00002280
               ELSE IF VP-CHANNEL NOT = 'D'                             00002290
                   MOVE 'VP0003' TO VP-RESULT                           00002300
               ELSE IF VP-AMOUNT < WS-MIN                               00002310
                    OR VP-AMOUNT > WS-MAX                               00002320
                   MOVE 'VP0004' TO VP-RESULT                           00002330
               ELSE                                                     00002340
                   MOVE WS-RATE TO VP-RATE                              00002350
               END-IF END-IF END-IF                                     00002360
             WHEN 015                                                   00002370
               MOVE 50 TO WS-MIN                                        00002380
               MOVE 40736 TO WS-MAX                                     00002390
               MOVE 0.1282 TO WS-RATE                                   00002400
               IF VP-STATE NOT = 'A'                                    00002410
                   MOVE 'VP0002' TO VP-RESULT                           00002420
               ELSE IF VP-CHANNEL NOT = 'S'                             00002430
                   MOVE 'VP0003' TO VP-RESULT                           00002440
               ELSE IF VP-AMOUNT < WS-MIN                               00002450
                    OR VP-AMOUNT > WS-MAX                               00002460
                   MOVE 'VP0004' TO VP-RESULT                           00002470
               ELSE                                                     00002480
                   MOVE WS-RATE TO VP-RATE                              00002490
               END-IF END-IF END-IF                                     00002500
             WHEN 016                                                   00002510
               MOVE 57 TO WS-MIN                                        00002520
               MOVE 40780 TO WS-MAX                                     00002530
               MOVE 0.1293 TO WS-RATE                                   00002540
               IF VP-STATE NOT = 'A'                                    00002550
                   MOVE 'VP0002' TO VP-RESULT                           00002560
               ELSE IF VP-CHANNEL NOT = 'T'                             00002570
                   MOVE 'VP0003' TO VP-RESULT                           00002580
               ELSE IF VP-AMOUNT < WS-MIN                               00002590
                    OR VP-AMOUNT > WS-MAX                               00002600
                   MOVE 'VP0004' TO VP-RESULT                           00002610
               ELSE                                                     00002620
                   MOVE WS-RATE TO VP-RATE                              00002630
               END-IF END-IF END-IF                                     00002640
             WHEN 017                                                   00002650
               MOVE 64 TO WS-MIN                                        00002660
               MOVE 40824 TO WS-MAX                                     00002670
               MOVE 0.1304 TO WS-RATE                                   00002680
               IF VP-STATE NOT = 'A'                                    00002690
                   MOVE 'VP0002' TO VP-RESULT                           00002700
               ELSE IF VP-CHANNEL NOT = 'D'                             00002710
                   MOVE 'VP0003' TO VP-RESULT                           00002720
               ELSE IF VP-AMOUNT < WS-MIN                               00002730
                    OR VP-AMOUNT > WS-MAX                               00002740
                   MOVE 'VP0004' TO VP-RESULT                           00002750
               ELSE                                                     00002760
                   MOVE WS-RATE TO VP-RATE                              00002770
               END-IF END-IF END-IF                                     00002780
             WHEN 018                                                   00002790
               MOVE 71 TO WS-MIN                                        00002800
               MOVE 40868 TO WS-MAX                                     00002810
               MOVE 0.1315 TO WS-RATE                                   00002820
               IF VP-STATE NOT = 'A'                                    00002830
                   MOVE 'VP0002' TO VP-RESULT                           00002840
               ELSE IF VP-CHANNEL NOT = 'S'                             00002850
                   MOVE 'VP0003' TO VP-RESULT                           00002860
               ELSE IF VP-AMOUNT < WS-MIN                               00002870
                    OR VP-AMOUNT > WS-MAX                               00002880
                   MOVE 'VP0004' TO VP-RESULT                           00002890
               ELSE                                                     00002900
                   MOVE WS-RATE TO VP-RATE                              00002910
               END-IF END-IF END-IF                                     00002920
             WHEN 019                                                   00002930
               MOVE 78 TO WS-MIN                                        00002940
               MOVE 40912 TO WS-MAX                                     00002950
               MOVE 0.1326 TO WS-RATE                                   00002960
               IF VP-STATE NOT = 'A'                                    00002970
                   MOVE 'VP0002' TO VP-RESULT                           00002980
               ELSE IF VP-CHANNEL NOT = 'T'                             00002990
                   MOVE 'VP0003' TO VP-RESULT                           00003000
               ELSE IF VP-AMOUNT < WS-MIN                               00003010
                    OR VP-AMOUNT > WS-MAX                               00003020
                   MOVE 'VP0004' TO VP-RESULT                           00003030
               ELSE                                                     00003040
                   MOVE WS-RATE TO VP-RATE                              00003050
               END-IF END-IF END-IF                                     00003060
             WHEN 020                                                   00003070
               MOVE 85 TO WS-MIN                                        00003080
               MOVE 40956 TO WS-MAX                                     00003090
               MOVE 0.1337 TO WS-RATE                                   00003100
               IF VP-STATE NOT = 'A'                                    00003110
                   MOVE 'VP0002' TO VP-RESULT                           00003120
               ELSE IF VP-CHANNEL NOT = 'D'                             00003130
                   MOVE 'VP0003' TO VP-RESULT                           00003140
               ELSE IF VP-AMOUNT < WS-MIN                               00003150
                    OR VP-AMOUNT > WS-MAX                               00003160
                   MOVE 'VP0004' TO VP-RESULT                           00003170
               ELSE                                                     00003180
                   MOVE WS-RATE TO VP-RATE                              00003190
               END-IF END-IF END-IF                                     00003200
             WHEN 021                                                   00003210
               MOVE 92 TO WS-MIN                                        00003220
               MOVE 41000 TO WS-MAX                                     00003230
               MOVE 0.1348 TO WS-RATE                                   00003240
               IF VP-STATE NOT = 'A'                                    00003250
                   MOVE 'VP0002' TO VP-RESULT                           00003260
               ELSE IF VP-CHANNEL NOT = 'S'                             00003270
                   MOVE 'VP0003' TO VP-RESULT                           00003280
               ELSE IF VP-AMOUNT < WS-MIN                               00003290
                    OR VP-AMOUNT > WS-MAX                               00003300
                   MOVE 'VP0004' TO VP-RESULT                           00003310
               ELSE                                                     00003320
                   MOVE WS-RATE TO VP-RATE                              00003330
               END-IF END-IF END-IF                                     00003340
             WHEN 022                                                   00003350
               MOVE 99 TO WS-MIN                                        00003360
               MOVE 41044 TO WS-MAX                                     00003370
               MOVE 0.1359 TO WS-RATE                                   00003380
               IF VP-STATE NOT = 'A'                                    00003390
                   MOVE 'VP0002' TO VP-RESULT                           00003400
               ELSE IF VP-CHANNEL NOT = 'T'                             00003410
                   MOVE 'VP0003' TO VP-RESULT                           00003420
               ELSE IF VP-AMOUNT < WS-MIN                               00003430
                    OR VP-AMOUNT > WS-MAX                               00003440
                   MOVE 'VP0004' TO VP-RESULT                           00003450
               ELSE                                                     00003460
                   MOVE WS-RATE TO VP-RATE                              00003470
               END-IF END-IF END-IF                                     00003480
             WHEN 023                                                   00003490
               MOVE 106 TO WS-MIN                                       00003500
               MOVE 41088 TO WS-MAX                                     00003510
               MOVE 0.1370 TO WS-RATE                                   00003520
               IF VP-STATE NOT = 'A'                                    00003530
                   MOVE 'VP0002' TO VP-RESULT                           00003540
               ELSE IF VP-CHANNEL NOT = 'D'                             00003550
                   MOVE 'VP0003' TO VP-RESULT                           00003560
               ELSE IF VP-AMOUNT < WS-MIN                               00003570
                    OR VP-AMOUNT > WS-MAX                               00003580
                   MOVE 'VP0004' TO VP-RESULT                           00003590
               ELSE                                                     00003600
                   MOVE WS-RATE TO VP-RATE                              00003610
               END-IF END-IF END-IF                                     00003620
             WHEN 024                                                   00003630
               MOVE 113 TO WS-MIN                                       00003640
               MOVE 41132 TO WS-MAX                                     00003650
               MOVE 0.1381 TO WS-RATE                                   00003660
               IF VP-STATE NOT = 'A'                                    00003670
                   MOVE 'VP0002' TO VP-RESULT                           00003680
               ELSE IF VP-CHANNEL NOT = 'S'                             00003690
                   MOVE 'VP0003' TO VP-RESULT                           00003700
               ELSE IF VP-AMOUNT < WS-MIN                               00003710
                    OR VP-AMOUNT > WS-MAX                               00003720
                   MOVE 'VP0004' TO VP-RESULT                           00003730
               ELSE                                                     00003740
                   MOVE WS-RATE TO VP-RATE                              00003750
               END-IF END-IF END-IF                                     00003760
             WHEN 025                                                   00003770
               MOVE 120 TO WS-MIN                                       00003780
               MOVE 41176 TO WS-MAX                                     00003790
               MOVE 0.1392 TO WS-RATE                                   00003800
               IF VP-STATE NOT = 'A'                                    00003810
                   MOVE 'VP0002' TO VP-RESULT                           00003820
               ELSE IF VP-CHANNEL NOT = 'T'                             00003830
                   MOVE 'VP0003' TO VP-RESULT                           00003840
               ELSE IF VP-AMOUNT < WS-MIN                               00003850
                    OR VP-AMOUNT > WS-MAX                               00003860
                   MOVE 'VP0004' TO VP-RESULT                           00003870
               ELSE                                                     00003880
                   MOVE WS-RATE TO VP-RATE                              00003890
               END-IF END-IF END-IF                                     00003900
             WHEN 026                                                   00003910
               MOVE 127 TO WS-MIN                                       00003920
               MOVE 41220 TO WS-MAX                                     00003930
               MOVE 0.1403 TO WS-RATE                                   00003940
               IF VP-STATE NOT = 'A'                                    00003950
                   MOVE 'VP0002' TO VP-RESULT                           00003960
               ELSE IF VP-CHANNEL NOT = 'D'                             00003970
                   MOVE 'VP0003' TO VP-RESULT                           00003980
               ELSE IF VP-AMOUNT < WS-MIN                               00003990
                    OR VP-AMOUNT > WS-MAX                               00004000
                   MOVE 'VP0004' TO VP-RESULT                           00004010
               ELSE                                                     00004020
                   MOVE WS-RATE TO VP-RATE                              00004030
               END-IF END-IF END-IF                                     00004040
             WHEN 027                                                   00004050
               MOVE 134 TO WS-MIN                                       00004060
               MOVE 41264 TO WS-MAX                                     00004070
               MOVE 0.1414 TO WS-RATE                                   00004080
               IF VP-STATE NOT = 'A'                                    00004090
                   MOVE 'VP0002' TO VP-RESULT                           00004100
               ELSE IF VP-CHANNEL NOT = 'S'                             00004110
                   MOVE 'VP0003' TO VP-RESULT                           00004120
               ELSE IF VP-AMOUNT < WS-MIN                               00004130
                    OR VP-AMOUNT > WS-MAX                               00004140
                   MOVE 'VP0004' TO VP-RESULT                           00004150
               ELSE                                                     00004160
                   MOVE WS-RATE TO VP-RATE                              00004170
               END-IF END-IF END-IF                                     00004180
             WHEN 028                                                   00004190
               MOVE 141 TO WS-MIN                                       00004200
               MOVE 41308 TO WS-MAX                                     00004210
               MOVE 0.1425 TO WS-RATE                                   00004220
               IF VP-STATE NOT = 'A'                                    00004230
                   MOVE 'VP0002' TO VP-RESULT                           00004240
               ELSE IF VP-CHANNEL NOT = 'T'                             00004250
                   MOVE 'VP0003' TO VP-RESULT                           00004260
               ELSE IF VP-AMOUNT < WS-MIN                               00004270
                    OR VP-AMOUNT > WS-MAX                               00004280
                   MOVE 'VP0004' TO VP-RESULT                           00004290
               ELSE                                                     00004300
                   MOVE WS-RATE TO VP-RATE                              00004310
               END-IF END-IF END-IF                                     00004320
             WHEN 029                                                   00004330
               MOVE 148 TO WS-MIN                                       00004340
               MOVE 41352 TO WS-MAX                                     00004350
               MOVE 0.1436 TO WS-RATE                                   00004360
               IF VP-STATE NOT = 'A'                                    00004370
                   MOVE 'VP0002' TO VP-RESULT                           00004380
               ELSE IF VP-CHANNEL NOT = 'D'                             00004390
                   MOVE 'VP0003' TO VP-RESULT                           00004400
               ELSE IF VP-AMOUNT < WS-MIN                               00004410
                    OR VP-AMOUNT > WS-MAX                               00004420
                   MOVE 'VP0004' TO VP-RESULT                           00004430
               ELSE                                                     00004440
                   MOVE WS-RATE TO VP-RATE                              00004450
               END-IF END-IF END-IF                                     00004460
             WHEN 030                                                   00004470
               MOVE 155 TO WS-MIN                                       00004480
               MOVE 41396 TO WS-MAX                                     00004490
               MOVE 0.1447 TO WS-RATE                                   00004500
               IF VP-STATE NOT = 'A'                                    00004510
                   MOVE 'VP0002' TO VP-RESULT                           00004520
               ELSE IF VP-CHANNEL NOT = 'S'                             00004530
                   MOVE 'VP0003' TO VP-RESULT                           00004540
               ELSE IF VP-AMOUNT < WS-MIN                               00004550
                    OR VP-AMOUNT > WS-MAX                               00004560
                   MOVE 'VP0004' TO VP-RESULT                           00004570
               ELSE                                                     00004580
                   MOVE WS-RATE TO VP-RATE                              00004590
               END-IF END-IF END-IF                                     00004600
             WHEN 031                                                   00004610
               MOVE 162 TO WS-MIN                                       00004620
               MOVE 41440 TO WS-MAX                                     00004630
               MOVE 0.1458 TO WS-RATE                                   00004640
               IF VP-STATE NOT = 'A'                                    00004650
                   MOVE 'VP0002' TO VP-RESULT                           00004660
               ELSE IF VP-CHANNEL NOT = 'T'                             00004670
                   MOVE 'VP0003' TO VP-RESULT                           00004680
               ELSE IF VP-AMOUNT < WS-MIN                               00004690
                    OR VP-AMOUNT > WS-MAX                               00004700
                   MOVE 'VP0004' TO VP-RESULT                           00004710
               ELSE                                                     00004720
                   MOVE WS-RATE TO VP-RATE                              00004730
               END-IF END-IF END-IF                                     00004740
             WHEN 032                                                   00004750
               MOVE 169 TO WS-MIN                                       00004760
               MOVE 41484 TO WS-MAX                                     00004770
               MOVE 0.1469 TO WS-RATE                                   00004780
               IF VP-STATE NOT = 'A'                                    00004790
                   MOVE 'VP0002' TO VP-RESULT                           00004800
               ELSE IF VP-CHANNEL NOT = 'D'                             00004810
                   MOVE 'VP0003' TO VP-RESULT                           00004820
               ELSE IF VP-AMOUNT < WS-MIN                               00004830
                    OR VP-AMOUNT > WS-MAX                               00004840
                   MOVE 'VP0004' TO VP-RESULT                           00004850
               ELSE                                                     00004860
                   MOVE WS-RATE TO VP-RATE                              00004870
               END-IF END-IF END-IF                                     00004880
             WHEN 033                                                   00004890
               MOVE 176 TO WS-MIN                                       00004900
               MOVE 41528 TO WS-MAX                                     00004910
               MOVE 0.1480 TO WS-RATE                                   00004920
               IF VP-STATE NOT = 'A'                                    00004930
                   MOVE 'VP0002' TO VP-RESULT                           00004940
               ELSE IF VP-CHANNEL NOT = 'S'                             00004950
                   MOVE 'VP0003' TO VP-RESULT                           00004960
               ELSE IF VP-AMOUNT < WS-MIN                               00004970
                    OR VP-AMOUNT > WS-MAX                               00004980
                   MOVE 'VP0004' TO VP-RESULT                           00004990
               ELSE                                                     00005000
                   MOVE WS-RATE TO VP-RATE                              00005010
               END-IF END-IF END-IF                                     00005020
             WHEN 034                                                   00005030
               MOVE 183 TO WS-MIN                                       00005040
               MOVE 41572 TO WS-MAX                                     00005050
               MOVE 0.1491 TO WS-RATE                                   00005060
               IF VP-STATE NOT = 'A'                                    00005070
                   MOVE 'VP0002' TO VP-RESULT                           00005080
               ELSE IF VP-CHANNEL NOT = 'T'                             00005090
                   MOVE 'VP0003' TO VP-RESULT                           00005100
               ELSE IF VP-AMOUNT < WS-MIN                               00005110
                    OR VP-AMOUNT > WS-MAX                               00005120
                   MOVE 'VP0004' TO VP-RESULT                           00005130
               ELSE                                                     00005140
                   MOVE WS-RATE TO VP-RATE                              00005150
               END-IF END-IF END-IF                                     00005160
             WHEN 035                                                   00005170
               MOVE 190 TO WS-MIN                                       00005180
               MOVE 41616 TO WS-MAX                                     00005190
               MOVE 0.1502 TO WS-RATE                                   00005200
               IF VP-STATE NOT = 'A'                                    00005210
                   MOVE 'VP0002' TO VP-RESULT                           00005220
               ELSE IF VP-CHANNEL NOT = 'D'                             00005230
                   MOVE 'VP0003' TO VP-RESULT                           00005240
               ELSE IF VP-AMOUNT < WS-MIN                               00005250
                    OR VP-AMOUNT > WS-MAX                               00005260
                   MOVE 'VP0004' TO VP-RESULT                           00005270
               ELSE                                                     00005280
                   MOVE WS-RATE TO VP-RATE                              00005290
               END-IF END-IF END-IF                                     00005300
             WHEN 036                                                   00005310
               MOVE 197 TO WS-MIN                                       00005320
               MOVE 41660 TO WS-MAX                                     00005330
               MOVE 0.1513 TO WS-RATE                                   00005340
               IF VP-STATE NOT = 'A'                                    00005350
                   MOVE 'VP0002' TO VP-RESULT                           00005360
               ELSE IF VP-CHANNEL NOT = 'S'                             00005370
                   MOVE 'VP0003' TO VP-RESULT                           00005380
               ELSE IF VP-AMOUNT < WS-MIN                               00005390
                    OR VP-AMOUNT > WS-MAX                               00005400
                   MOVE 'VP0004' TO VP-RESULT                           00005410
               ELSE                                                     00005420
                   MOVE WS-RATE TO VP-RATE                              00005430
               END-IF END-IF END-IF                                     00005440
             WHEN 037                                                   00005450
               MOVE 204 TO WS-MIN                                       00005460
               MOVE 41704 TO WS-MAX                                     00005470
               MOVE 0.1524 TO WS-RATE                                   00005480
               IF VP-STATE NOT = 'A'                                    00005490
                   MOVE 'VP0002' TO VP-RESULT                           00005500
               ELSE IF VP-CHANNEL NOT = 'T'                             00005510
                   MOVE 'VP0003' TO VP-RESULT                           00005520
               ELSE IF VP-AMOUNT < WS-MIN                               00005530
                    OR VP-AMOUNT > WS-MAX                               00005540
                   MOVE 'VP0004' TO VP-RESULT                           00005550
               ELSE                                                     00005560
                   MOVE WS-RATE TO VP-RATE                              00005570
               END-IF END-IF END-IF                                     00005580
             WHEN 038                                                   00005590
               MOVE 211 TO WS-MIN                                       00005600
               MOVE 41748 TO WS-MAX                                     00005610
               MOVE 0.1535 TO WS-RATE                                   00005620
               IF VP-STATE NOT = 'A'                                    00005630
                   MOVE 'VP0002' TO VP-RESULT                           00005640
               ELSE IF VP-CHANNEL NOT = 'D'                             00005650
                   MOVE 'VP0003' TO VP-RESULT                           00005660
               ELSE IF VP-AMOUNT < WS-MIN                               00005670
                    OR VP-AMOUNT > WS-MAX                               00005680
                   MOVE 'VP0004' TO VP-RESULT                           00005690
               ELSE                                                     00005700
                   MOVE WS-RATE TO VP-RATE                              00005710
               END-IF END-IF END-IF                                     00005720
             WHEN 039                                                   00005730
               MOVE 218 TO WS-MIN                                       00005740
               MOVE 41792 TO WS-MAX                                     00005750
               MOVE 0.1546 TO WS-RATE                                   00005760
               IF VP-STATE NOT = 'A'                                    00005770
                   MOVE 'VP0002' TO VP-RESULT                           00005780
               ELSE IF VP-CHANNEL NOT = 'S'                             00005790
                   MOVE 'VP0003' TO VP-RESULT                           00005800
               ELSE IF VP-AMOUNT < WS-MIN                               00005810
                    OR VP-AMOUNT > WS-MAX                               00005820
                   MOVE 'VP0004' TO VP-RESULT                           00005830
               ELSE                                                     00005840
                   MOVE WS-RATE TO VP-RATE                              00005850
               END-IF END-IF END-IF                                     00005860
             WHEN 040                                                   00005870
               MOVE 225 TO WS-MIN                                       00005880
               MOVE 41836 TO WS-MAX                                     00005890
               MOVE 0.1557 TO WS-RATE                                   00005900
               IF VP-STATE NOT = 'A'                                    00005910
                   MOVE 'VP0002' TO VP-RESULT                           00005920
               ELSE IF VP-CHANNEL NOT = 'T'                             00005930
                   MOVE 'VP0003' TO VP-RESULT                           00005940
               ELSE IF VP-AMOUNT < WS-MIN                               00005950
                    OR VP-AMOUNT > WS-MAX                               00005960
                   MOVE 'VP0004' TO VP-RESULT                           00005970
               ELSE                                                     00005980
                   MOVE WS-RATE TO VP-RATE                              00005990
               END-IF END-IF END-IF                                     00006000
             WHEN 041                                                   00006010
               MOVE 232 TO WS-MIN                                       00006020
               MOVE 41880 TO WS-MAX                                     00006030
               MOVE 0.1568 TO WS-RATE                                   00006040
               IF VP-STATE NOT = 'A'                                    00006050
                   MOVE 'VP0002' TO VP-RESULT                           00006060
               ELSE IF VP-CHANNEL NOT = 'D'                             00006070
                   MOVE 'VP0003' TO VP-RESULT                           00006080
               ELSE IF VP-AMOUNT < WS-MIN                               00006090
                    OR VP-AMOUNT > WS-MAX                               00006100
                   MOVE 'VP0004' TO VP-RESULT                           00006110
               ELSE                                                     00006120
                   MOVE WS-RATE TO VP-RATE                              00006130
               END-IF END-IF END-IF                                     00006140
             WHEN 042                                                   00006150
               MOVE 239 TO WS-MIN                                       00006160
               MOVE 41924 TO WS-MAX                                     00006170
               MOVE 0.1579 TO WS-RATE                                   00006180
               IF VP-STATE NOT = 'A'                                    00006190
                   MOVE 'VP0002' TO VP-RESULT                           00006200
               ELSE IF VP-CHANNEL NOT = 'S'                             00006210
                   MOVE 'VP0003' TO VP-RESULT                           00006220
               ELSE IF VP-AMOUNT < WS-MIN                               00006230
                    OR VP-AMOUNT > WS-MAX                               00006240
                   MOVE 'VP0004' TO VP-RESULT                           00006250
               ELSE                                                     00006260
                   MOVE WS-RATE TO VP-RATE                              00006270
               END-IF END-IF END-IF                                     00006280
             WHEN 043                                                   00006290
               MOVE 246 TO WS-MIN                                       00006300
               MOVE 41968 TO WS-MAX                                     00006310
               MOVE 0.1590 TO WS-RATE                                   00006320
               IF VP-STATE NOT = 'A'                                    00006330
                   MOVE 'VP0002' TO VP-RESULT                           00006340
               ELSE IF VP-CHANNEL NOT = 'T'                             00006350
                   MOVE 'VP0003' TO VP-RESULT                           00006360
               ELSE IF VP-AMOUNT < WS-MIN                               00006370
                    OR VP-AMOUNT > WS-MAX                               00006380
                   MOVE 'VP0004' TO VP-RESULT                           00006390
               ELSE                                                     00006400
                   MOVE WS-RATE TO VP-RATE                              00006410
               END-IF END-IF END-IF                                     00006420
             WHEN 044                                                   00006430
               MOVE 253 TO WS-MIN                                       00006440
               MOVE 42012 TO WS-MAX                                     00006450
               MOVE 0.1601 TO WS-RATE                                   00006460
               IF VP-STATE NOT = 'A'                                    00006470
                   MOVE 'VP0002' TO VP-RESULT                           00006480
               ELSE IF VP-CHANNEL NOT = 'D'                             00006490
                   MOVE 'VP0003' TO VP-RESULT                           00006500
               ELSE IF VP-AMOUNT < WS-MIN                               00006510
                    OR VP-AMOUNT > WS-MAX                               00006520
                   MOVE 'VP0004' TO VP-RESULT                           00006530
               ELSE                                                     00006540
                   MOVE WS-RATE TO VP-RATE                              00006550
               END-IF END-IF END-IF                                     00006560
             WHEN 045                                                   00006570
               MOVE 260 TO WS-MIN                                       00006580
               MOVE 42056 TO WS-MAX                                     00006590
               MOVE 0.1612 TO WS-RATE                                   00006600
               IF VP-STATE NOT = 'A'                                    00006610
                   MOVE 'VP0002' TO VP-RESULT                           00006620
               ELSE IF VP-CHANNEL NOT = 'S'                             00006630
                   MOVE 'VP0003' TO VP-RESULT                           00006640
               ELSE IF VP-AMOUNT < WS-MIN                               00006650
                    OR VP-AMOUNT > WS-MAX                               00006660
                   MOVE 'VP0004' TO VP-RESULT                           00006670
               ELSE                                                     00006680
                   MOVE WS-RATE TO VP-RATE                              00006690
               END-IF END-IF END-IF                                     00006700
             WHEN 046                                                   00006710
               MOVE 267 TO WS-MIN                                       00006720
               MOVE 42100 TO WS-MAX                                     00006730
               MOVE 0.1623 TO WS-RATE                                   00006740
               IF VP-STATE NOT = 'A'                                    00006750
                   MOVE 'VP0002' TO VP-RESULT                           00006760
               ELSE IF VP-CHANNEL NOT = 'T'                             00006770
                   MOVE 'VP0003' TO VP-RESULT                           00006780
               ELSE IF VP-AMOUNT < WS-MIN                               00006790
                    OR VP-AMOUNT > WS-MAX                               00006800
                   MOVE 'VP0004' TO VP-RESULT                           00006810
               ELSE                                                     00006820
                   MOVE WS-RATE TO VP-RATE                              00006830
               END-IF END-IF END-IF                                     00006840
             WHEN 047                                                   00006850
               MOVE 274 TO WS-MIN                                       00006860
               MOVE 42144 TO WS-MAX                                     00006870
               MOVE 0.1634 TO WS-RATE                                   00006880
               IF VP-STATE NOT = 'A'                                    00006890
                   MOVE 'VP0002' TO VP-RESULT                           00006900
               ELSE IF VP-CHANNEL NOT = 'D'                             00006910
                   MOVE 'VP0003' TO VP-RESULT                           00006920
               ELSE IF VP-AMOUNT < WS-MIN                               00006930
                    OR VP-AMOUNT > WS-MAX                               00006940
                   MOVE 'VP0004' TO VP-RESULT                           00006950
               ELSE                                                     00006960
                   MOVE WS-RATE TO VP-RATE                              00006970
               END-IF END-IF END-IF                                     00006980
             WHEN 048                                                   00006990
               MOVE 281 TO WS-MIN                                       00007000
               MOVE 42188 TO WS-MAX                                     00007010
               MOVE 0.1645 TO WS-RATE                                   00007020
               IF VP-STATE NOT = 'A'                                    00007030
                   MOVE 'VP0002' TO VP-RESULT                           00007040
               ELSE IF VP-CHANNEL NOT = 'S'                             00007050
                   MOVE 'VP0003' TO VP-RESULT                           00007060
               ELSE IF VP-AMOUNT < WS-MIN                               00007070
                    OR VP-AMOUNT > WS-MAX                               00007080
                   MOVE 'VP0004' TO VP-RESULT                           00007090
               ELSE                                                     00007100
                   MOVE WS-RATE TO VP-RATE                              00007110
               END-IF END-IF END-IF                                     00007120
             WHEN 049                                                   00007130
               MOVE 288 TO WS-MIN                                       00007140
               MOVE 42232 TO WS-MAX                                     00007150
               MOVE 0.1656 TO WS-RATE                                   00007160
               IF VP-STATE NOT = 'A'                                    00007170
                   MOVE 'VP0002' TO VP-RESULT                           00007180
               ELSE IF VP-CHANNEL NOT = 'T'                             00007190
                   MOVE 'VP0003' TO VP-RESULT                           00007200
               ELSE IF VP-AMOUNT < WS-MIN                               00007210
                    OR VP-AMOUNT > WS-MAX                               00007220
                   MOVE 'VP0004' TO VP-RESULT                           00007230
               ELSE                                                     00007240
                   MOVE WS-RATE TO VP-RATE                              00007250
               END-IF END-IF END-IF                                     00007260
             WHEN 050                                                   00007270
               MOVE 295 TO WS-MIN                                       00007280
               MOVE 42276 TO WS-MAX                                     00007290
               MOVE 0.1667 TO WS-RATE                                   00007300
               IF VP-STATE NOT = 'A'                                    00007310
                   MOVE 'VP0002' TO VP-RESULT                           00007320
               ELSE IF VP-CHANNEL NOT = 'D'                             00007330
                   MOVE 'VP0003' TO VP-RESULT                           00007340
               ELSE IF VP-AMOUNT < WS-MIN                               00007350
                    OR VP-AMOUNT > WS-MAX                               00007360
                   MOVE 'VP0004' TO VP-RESULT                           00007370
               ELSE                                                     00007380
                   MOVE WS-RATE TO VP-RATE                              00007390
               END-IF END-IF END-IF                                     00007400
             WHEN 051                                                   00007410
               MOVE 302 TO WS-MIN                                       00007420
               MOVE 42320 TO WS-MAX                                     00007430
               MOVE 0.1678 TO WS-RATE                                   00007440
               IF VP-STATE NOT = 'A'                                    00007450
                   MOVE 'VP0002' TO VP-RESULT                           00007460
               ELSE IF VP-CHANNEL NOT = 'S'                             00007470
                   MOVE 'VP0003' TO VP-RESULT                           00007480
               ELSE IF VP-AMOUNT < WS-MIN                               00007490
                    OR VP-AMOUNT > WS-MAX                               00007500
                   MOVE 'VP0004' TO VP-RESULT                           00007510
               ELSE                                                     00007520
                   MOVE WS-RATE TO VP-RATE                              00007530
               END-IF END-IF END-IF                                     00007540
             WHEN 052                                                   00007550
               MOVE 309 TO WS-MIN                                       00007560
               MOVE 42364 TO WS-MAX                                     00007570
               MOVE 0.1689 TO WS-RATE                                   00007580
               IF VP-STATE NOT = 'A'                                    00007590
                   MOVE 'VP0002' TO VP-RESULT                           00007600
               ELSE IF VP-CHANNEL NOT = 'T'                             00007610
                   MOVE 'VP0003' TO VP-RESULT                           00007620
               ELSE IF VP-AMOUNT < WS-MIN                               00007630
                    OR VP-AMOUNT > WS-MAX                               00007640
                   MOVE 'VP0004' TO VP-RESULT                           00007650
               ELSE                                                     00007660
                   MOVE WS-RATE TO VP-RATE                              00007670
               END-IF END-IF END-IF                                     00007680
             WHEN 053                                                   00007690
               MOVE 316 TO WS-MIN                                       00007700
               MOVE 42408 TO WS-MAX                                     00007710
               MOVE 0.1700 TO WS-RATE                                   00007720
               IF VP-STATE NOT = 'A'                                    00007730
                   MOVE 'VP0002' TO VP-RESULT                           00007740
               ELSE IF VP-CHANNEL NOT = 'D'                             00007750
                   MOVE 'VP0003' TO VP-RESULT                           00007760
               ELSE IF VP-AMOUNT < WS-MIN                               00007770
                    OR VP-AMOUNT > WS-MAX                               00007780
                   MOVE 'VP0004' TO VP-RESULT                           00007790
               ELSE                                                     00007800
                   MOVE WS-RATE TO VP-RATE                              00007810
               END-IF END-IF END-IF                                     00007820
             WHEN 054                                                   00007830
               MOVE 323 TO WS-MIN                                       00007840
               MOVE 42452 TO WS-MAX                                     00007850
               MOVE 0.1711 TO WS-RATE                                   00007860
               IF VP-STATE NOT = 'A'                                    00007870
                   MOVE 'VP0002' TO VP-RESULT                           00007880
               ELSE IF VP-CHANNEL NOT = 'S'                             00007890
                   MOVE 'VP0003' TO VP-RESULT                           00007900
               ELSE IF VP-AMOUNT < WS-MIN                               00007910
                    OR VP-AMOUNT > WS-MAX                               00007920
                   MOVE 'VP0004' TO VP-RESULT                           00007930
               ELSE                                                     00007940
                   MOVE WS-RATE TO VP-RATE                              00007950
               END-IF END-IF END-IF                                     00007960
             WHEN 055                                                   00007970
               MOVE 330 TO WS-MIN                                       00007980
               MOVE 42496 TO WS-MAX                                     00007990
               MOVE 0.1722 TO WS-RATE                                   00008000
               IF VP-STATE NOT = 'A'                                    00008010
                   MOVE 'VP0002' TO VP-RESULT                           00008020
               ELSE IF VP-CHANNEL NOT = 'T'                             00008030
                   MOVE 'VP0003' TO VP-RESULT                           00008040
               ELSE IF VP-AMOUNT < WS-MIN                               00008050
                    OR VP-AMOUNT > WS-MAX                               00008060
                   MOVE 'VP0004' TO VP-RESULT                           00008070
               ELSE                                                     00008080
                   MOVE WS-RATE TO VP-RATE                              00008090
               END-IF END-IF END-IF                                     00008100
             WHEN 056                                                   00008110
               MOVE 337 TO WS-MIN                                       00008120
               MOVE 42540 TO WS-MAX                                     00008130
               MOVE 0.1733 TO WS-RATE                                   00008140
               IF VP-STATE NOT = 'A'                                    00008150
                   MOVE 'VP0002' TO VP-RESULT                           00008160
               ELSE IF VP-CHANNEL NOT = 'D'                             00008170
                   MOVE 'VP0003' TO VP-RESULT                           00008180
               ELSE IF VP-AMOUNT < WS-MIN                               00008190
                    OR VP-AMOUNT > WS-MAX                               00008200
                   MOVE 'VP0004' TO VP-RESULT                           00008210
               ELSE                                                     00008220
                   MOVE WS-RATE TO VP-RATE                              00008230
               END-IF END-IF END-IF                                     00008240
             WHEN 057                                                   00008250
               MOVE 344 TO WS-MIN                                       00008260
               MOVE 42584 TO WS-MAX                                     00008270
               MOVE 0.1744 TO WS-RATE                                   00008280
               IF VP-STATE NOT = 'A'                                    00008290
                   MOVE 'VP0002' TO VP-RESULT                           00008300
               ELSE IF VP-CHANNEL NOT = 'S'                             00008310
                   MOVE 'VP0003' TO VP-RESULT                           00008320
               ELSE IF VP-AMOUNT < WS-MIN                               00008330
                    OR VP-AMOUNT > WS-MAX                               00008340
                   MOVE 'VP0004' TO VP-RESULT                           00008350
               ELSE                                                     00008360
                   MOVE WS-RATE TO VP-RATE                              00008370
               END-IF END-IF END-IF                                     00008380
             WHEN 058                                                   00008390
               MOVE 351 TO WS-MIN                                       00008400
               MOVE 42628 TO WS-MAX                                     00008410
               MOVE 0.1755 TO WS-RATE                                   00008420
               IF VP-STATE NOT = 'A'                                    00008430
                   MOVE 'VP0002' TO VP-RESULT                           00008440
               ELSE IF VP-CHANNEL NOT = 'T'                             00008450
                   MOVE 'VP0003' TO VP-RESULT                           00008460
               ELSE IF VP-AMOUNT < WS-MIN                               00008470
                    OR VP-AMOUNT > WS-MAX                               00008480
                   MOVE 'VP0004' TO VP-RESULT                           00008490
               ELSE                                                     00008500
                   MOVE WS-RATE TO VP-RATE                              00008510
               END-IF END-IF END-IF                                     00008520
             WHEN 059                                                   00008530
               MOVE 358 TO WS-MIN                                       00008540
               MOVE 42672 TO WS-MAX                                     00008550
               MOVE 0.1766 TO WS-RATE                                   00008560
               IF VP-STATE NOT = 'A'                                    00008570
                   MOVE 'VP0002' TO VP-RESULT                           00008580
               ELSE IF VP-CHANNEL NOT = 'D'                             00008590
                   MOVE 'VP0003' TO VP-RESULT                           00008600
               ELSE IF VP-AMOUNT < WS-MIN                               00008610
                    OR VP-AMOUNT > WS-MAX                               00008620
                   MOVE 'VP0004' TO VP-RESULT                           00008630
               ELSE                                                     00008640
                   MOVE WS-RATE TO VP-RATE                              00008650
               END-IF END-IF END-IF                                     00008660
             WHEN 060                                                   00008670
               MOVE 365 TO WS-MIN                                       00008680
               MOVE 42716 TO WS-MAX                                     00008690
               MOVE 0.1777 TO WS-RATE                                   00008700
               IF VP-STATE NOT = 'A'                                    00008710
                   MOVE 'VP0002' TO VP-RESULT                           00008720
               ELSE IF VP-CHANNEL NOT = 'S'                             00008730
                   MOVE 'VP0003' TO VP-RESULT                           00008740
               ELSE IF VP-AMOUNT < WS-MIN                               00008750
                    OR VP-AMOUNT > WS-MAX                               00008760
                   MOVE 'VP0004' TO VP-RESULT                           00008770
               ELSE                                                     00008780
                   MOVE WS-RATE TO VP-RATE                              00008790
               END-IF END-IF END-IF                                     00008800
             WHEN 061                                                   00008810
               MOVE 372 TO WS-MIN                                       00008820
               MOVE 42760 TO WS-MAX                                     00008830
               MOVE 0.1788 TO WS-RATE                                   00008840
               IF VP-STATE NOT = 'A'                                    00008850
                   MOVE 'VP0002' TO VP-RESULT                           00008860
               ELSE IF VP-CHANNEL NOT = 'T'                             00008870
                   MOVE 'VP0003' TO VP-RESULT                           00008880
               ELSE IF VP-AMOUNT < WS-MIN                               00008890
                    OR VP-AMOUNT > WS-MAX                               00008900
                   MOVE 'VP0004' TO VP-RESULT                           00008910
               ELSE                                                     00008920
                   MOVE WS-RATE TO VP-RATE                              00008930
               END-IF END-IF END-IF                                     00008940
             WHEN 062                                                   00008950
               MOVE 379 TO WS-MIN                                       00008960
               MOVE 42804 TO WS-MAX                                     00008970
               MOVE 0.1799 TO WS-RATE                                   00008980
               IF VP-STATE NOT = 'A'                                    00008990
                   MOVE 'VP0002' TO VP-RESULT                           00009000
               ELSE IF VP-CHANNEL NOT = 'D'                             00009010
                   MOVE 'VP0003' TO VP-RESULT                           00009020
               ELSE IF VP-AMOUNT < WS-MIN                               00009030
                    OR VP-AMOUNT > WS-MAX                               00009040
                   MOVE 'VP0004' TO VP-RESULT                           00009050
               ELSE                                                     00009060
                   MOVE WS-RATE TO VP-RATE                              00009070
               END-IF END-IF END-IF                                     00009080
             WHEN 063                                                   00009090
               MOVE 386 TO WS-MIN                                       00009100
               MOVE 42848 TO WS-MAX                                     00009110
               MOVE 0.1810 TO WS-RATE                                   00009120
               IF VP-STATE NOT = 'A'                                    00009130
                   MOVE 'VP0002' TO VP-RESULT                           00009140
               ELSE IF VP-CHANNEL NOT = 'S'                             00009150
                   MOVE 'VP0003' TO VP-RESULT                           00009160
               ELSE IF VP-AMOUNT < WS-MIN                               00009170
                    OR VP-AMOUNT > WS-MAX                               00009180
                   MOVE 'VP0004' TO VP-RESULT                           00009190
               ELSE                                                     00009200
                   MOVE WS-RATE TO VP-RATE                              00009210
               END-IF END-IF END-IF                                     00009220
             WHEN 064                                                   00009230
               MOVE 393 TO WS-MIN                                       00009240
               MOVE 42892 TO WS-MAX                                     00009250
               MOVE 0.1821 TO WS-RATE                                   00009260
               IF VP-STATE NOT = 'A'                                    00009270
                   MOVE 'VP0002' TO VP-RESULT                           00009280
               ELSE IF VP-CHANNEL NOT = 'T'                             00009290
                   MOVE 'VP0003' TO VP-RESULT                           00009300
               ELSE IF VP-AMOUNT < WS-MIN                               00009310
                    OR VP-AMOUNT > WS-MAX                               00009320
                   MOVE 'VP0004' TO VP-RESULT                           00009330
               ELSE                                                     00009340
                   MOVE WS-RATE TO VP-RATE                              00009350
               END-IF END-IF END-IF                                     00009360
             WHEN 065                                                   00009370
               MOVE 400 TO WS-MIN                                       00009380
               MOVE 42936 TO WS-MAX                                     00009390
               MOVE 0.1832 TO WS-RATE                                   00009400
               IF VP-STATE NOT = 'A'                                    00009410
                   MOVE 'VP0002' TO VP-RESULT                           00009420
               ELSE IF VP-CHANNEL NOT = 'D'                             00009430
                   MOVE 'VP0003' TO VP-RESULT                           00009440
               ELSE IF VP-AMOUNT < WS-MIN                               00009450
                    OR VP-AMOUNT > WS-MAX                               00009460
                   MOVE 'VP0004' TO VP-RESULT                           00009470
               ELSE                                                     00009480
                   MOVE WS-RATE TO VP-RATE                              00009490
               END-IF END-IF END-IF                                     00009500
             WHEN 066                                                   00009510
               MOVE 407 TO WS-MIN                                       00009520
               MOVE 42980 TO WS-MAX                                     00009530
               MOVE 0.1843 TO WS-RATE                                   00009540
               IF VP-STATE NOT = 'A'                                    00009550
                   MOVE 'VP0002' TO VP-RESULT                           00009560
               ELSE IF VP-CHANNEL NOT = 'S'                             00009570
                   MOVE 'VP0003' TO VP-RESULT                           00009580
               ELSE IF VP-AMOUNT < WS-MIN                               00009590
                    OR VP-AMOUNT > WS-MAX                               00009600
                   MOVE 'VP0004' TO VP-RESULT                           00009610
               ELSE                                                     00009620
                   MOVE WS-RATE TO VP-RATE                              00009630
               END-IF END-IF END-IF                                     00009640
             WHEN 067                                                   00009650
               MOVE 414 TO WS-MIN                                       00009660
               MOVE 43024 TO WS-MAX                                     00009670
               MOVE 0.1854 TO WS-RATE                                   00009680
               IF VP-STATE NOT = 'A'                                    00009690
                   MOVE 'VP0002' TO VP-RESULT                           00009700
               ELSE IF VP-CHANNEL NOT = 'T'                             00009710
                   MOVE 'VP0003' TO VP-RESULT                           00009720
               ELSE IF VP-AMOUNT < WS-MIN                               00009730
                    OR VP-AMOUNT > WS-MAX                               00009740
                   MOVE 'VP0004' TO VP-RESULT                           00009750
               ELSE                                                     00009760
                   MOVE WS-RATE TO VP-RATE                              00009770
               END-IF END-IF END-IF                                     00009780
             WHEN 068                                                   00009790
               MOVE 421 TO WS-MIN                                       00009800
               MOVE 43068 TO WS-MAX                                     00009810
               MOVE 0.1865 TO WS-RATE                                   00009820
               IF VP-STATE NOT = 'A'                                    00009830
                   MOVE 'VP0002' TO VP-RESULT                           00009840
               ELSE IF VP-CHANNEL NOT = 'D'                             00009850
                   MOVE 'VP0003' TO VP-RESULT                           00009860
               ELSE IF VP-AMOUNT < WS-MIN                               00009870
                    OR VP-AMOUNT > WS-MAX                               00009880
                   MOVE 'VP0004' TO VP-RESULT                           00009890
               ELSE                                                     00009900
                   MOVE WS-RATE TO VP-RATE                              00009910
               END-IF END-IF END-IF                                     00009920
             WHEN 069                                                   00009930
               MOVE 428 TO WS-MIN                                       00009940
               MOVE 43112 TO WS-MAX                                     00009950
               MOVE 0.1876 TO WS-RATE                                   00009960
               IF VP-STATE NOT = 'A'                                    00009970
                   MOVE 'VP0002' TO VP-RESULT                           00009980
               ELSE IF VP-CHANNEL NOT = 'S'                             00009990
                   MOVE 'VP0003' TO VP-RESULT                           00010000
               ELSE IF VP-AMOUNT < WS-MIN                               00010010
                    OR VP-AMOUNT > WS-MAX                               00010020
                   MOVE 'VP0004' TO VP-RESULT                           00010030
               ELSE                                                     00010040
                   MOVE WS-RATE TO VP-RATE                              00010050
               END-IF END-IF END-IF                                     00010060
             WHEN 070                                                   00010070
               MOVE 435 TO WS-MIN                                       00010080
               MOVE 43156 TO WS-MAX                                     00010090
               MOVE 0.1887 TO WS-RATE                                   00010100
               IF VP-STATE NOT = 'A'                                    00010110
                   MOVE 'VP0002' TO VP-RESULT                           00010120
               ELSE IF VP-CHANNEL NOT = 'T'                             00010130
                   MOVE 'VP0003' TO VP-RESULT                           00010140
               ELSE IF VP-AMOUNT < WS-MIN                               00010150
                    OR VP-AMOUNT > WS-MAX                               00010160
                   MOVE 'VP0004' TO VP-RESULT                           00010170
               ELSE                                                     00010180
                   MOVE WS-RATE TO VP-RATE                              00010190
               END-IF END-IF END-IF                                     00010200
             WHEN 071                                                   00010210
               MOVE 442 TO WS-MIN                                       00010220
               MOVE 43200 TO WS-MAX                                     00010230
               MOVE 0.1898 TO WS-RATE                                   00010240
               IF VP-STATE NOT = 'A'                                    00010250
                   MOVE 'VP0002' TO VP-RESULT                           00010260
               ELSE IF VP-CHANNEL NOT = 'D'                             00010270
                   MOVE 'VP0003' TO VP-RESULT                           00010280
               ELSE IF VP-AMOUNT < WS-MIN                               00010290
                    OR VP-AMOUNT > WS-MAX                               00010300
                   MOVE 'VP0004' TO VP-RESULT                           00010310
               ELSE                                                     00010320
                   MOVE WS-RATE TO VP-RATE                              00010330
               END-IF END-IF END-IF                                     00010340
             WHEN 072                                                   00010350
               MOVE 449 TO WS-MIN                                       00010360
               MOVE 43244 TO WS-MAX                                     00010370
               MOVE 0.1909 TO WS-RATE                                   00010380
               IF VP-STATE NOT = 'A'                                    00010390
                   MOVE 'VP0002' TO VP-RESULT                           00010400
               ELSE IF VP-CHANNEL NOT = 'S'                             00010410
                   MOVE 'VP0003' TO VP-RESULT                           00010420
               ELSE IF VP-AMOUNT < WS-MIN                               00010430
                    OR VP-AMOUNT > WS-MAX                               00010440
                   MOVE 'VP0004' TO VP-RESULT                           00010450
               ELSE                                                     00010460
                   MOVE WS-RATE TO VP-RATE                              00010470
               END-IF END-IF END-IF                                     00010480
             WHEN 073                                                   00010490
               MOVE 456 TO WS-MIN                                       00010500
               MOVE 43288 TO WS-MAX                                     00010510
               MOVE 0.1920 TO WS-RATE                                   00010520
               IF VP-STATE NOT = 'A'                                    00010530
                   MOVE 'VP0002' TO VP-RESULT                           00010540
               ELSE IF VP-CHANNEL NOT = 'T'                             00010550
                   MOVE 'VP0003' TO VP-RESULT                           00010560
               ELSE IF VP-AMOUNT < WS-MIN                               00010570
                    OR VP-AMOUNT > WS-MAX                               00010580
                   MOVE 'VP0004' TO VP-RESULT                           00010590
               ELSE                                                     00010600
                   MOVE WS-RATE TO VP-RATE                              00010610
               END-IF END-IF END-IF                                     00010620
             WHEN 074                                                   00010630
               MOVE 463 TO WS-MIN                                       00010640
               MOVE 43332 TO WS-MAX                                     00010650
               MOVE 0.1931 TO WS-RATE                                   00010660
               IF VP-STATE NOT = 'A'                                    00010670
                   MOVE 'VP0002' TO VP-RESULT                           00010680
               ELSE IF VP-CHANNEL NOT = 'D'                             00010690
                   MOVE 'VP0003' TO VP-RESULT                           00010700
               ELSE IF VP-AMOUNT < WS-MIN                               00010710
                    OR VP-AMOUNT > WS-MAX                               00010720
                   MOVE 'VP0004' TO VP-RESULT                           00010730
               ELSE                                                     00010740
                   MOVE WS-RATE TO VP-RATE                              00010750
               END-IF END-IF END-IF                                     00010760
             WHEN 075                                                   00010770
               MOVE 470 TO WS-MIN                                       00010780
               MOVE 43376 TO WS-MAX                                     00010790
               MOVE 0.1942 TO WS-RATE                                   00010800
               IF VP-STATE NOT = 'A'                                    00010810
                   MOVE 'VP0002' TO VP-RESULT                           00010820
               ELSE IF VP-CHANNEL NOT = 'S'                             00010830
                   MOVE 'VP0003' TO VP-RESULT                           00010840
               ELSE IF VP-AMOUNT < WS-MIN                               00010850
                    OR VP-AMOUNT > WS-MAX                               00010860
                   MOVE 'VP0004' TO VP-RESULT                           00010870
               ELSE                                                     00010880
                   MOVE WS-RATE TO VP-RATE                              00010890
               END-IF END-IF END-IF                                     00010900
             WHEN 076                                                   00010910
               MOVE 477 TO WS-MIN                                       00010920
               MOVE 43420 TO WS-MAX                                     00010930
               MOVE 0.1953 TO WS-RATE                                   00010940
               IF VP-STATE NOT = 'A'                                    00010950
                   MOVE 'VP0002' TO VP-RESULT                           00010960
               ELSE IF VP-CHANNEL NOT = 'T'                             00010970
                   MOVE 'VP0003' TO VP-RESULT                           00010980
               ELSE IF VP-AMOUNT < WS-MIN                               00010990
                    OR VP-AMOUNT > WS-MAX                               00011000
                   MOVE 'VP0004' TO VP-RESULT                           00011010
               ELSE                                                     00011020
                   MOVE WS-RATE TO VP-RATE                              00011030
               END-IF END-IF END-IF                                     00011040
             WHEN 077                                                   00011050
               MOVE 484 TO WS-MIN                                       00011060
               MOVE 43464 TO WS-MAX                                     00011070
               MOVE 0.1964 TO WS-RATE                                   00011080
               IF VP-STATE NOT = 'A'                                    00011090
                   MOVE 'VP0002' TO VP-RESULT                           00011100
               ELSE IF VP-CHANNEL NOT = 'D'                             00011110
                   MOVE 'VP0003' TO VP-RESULT                           00011120
               ELSE IF VP-AMOUNT < WS-MIN                               00011130
                    OR VP-AMOUNT > WS-MAX                               00011140
                   MOVE 'VP0004' TO VP-RESULT                           00011150
               ELSE                                                     00011160
                   MOVE WS-RATE TO VP-RATE                              00011170
               END-IF END-IF END-IF                                     00011180
             WHEN 078                                                   00011190
               MOVE 491 TO WS-MIN                                       00011200
               MOVE 43508 TO WS-MAX                                     00011210
               MOVE 0.1975 TO WS-RATE                                   00011220
               IF VP-STATE NOT = 'A'                                    00011230
                   MOVE 'VP0002' TO VP-RESULT                           00011240
               ELSE IF VP-CHANNEL NOT = 'S'                             00011250
                   MOVE 'VP0003' TO VP-RESULT                           00011260
               ELSE IF VP-AMOUNT < WS-MIN                               00011270
                    OR VP-AMOUNT > WS-MAX                               00011280
                   MOVE 'VP0004' TO VP-RESULT                           00011290
               ELSE                                                     00011300
                   MOVE WS-RATE TO VP-RATE                              00011310
               END-IF END-IF END-IF                                     00011320
             WHEN 079                                                   00011330
               MOVE 498 TO WS-MIN                                       00011340
               MOVE 43552 TO WS-MAX                                     00011350
               MOVE 0.1986 TO WS-RATE                                   00011360
               IF VP-STATE NOT = 'A'                                    00011370
                   MOVE 'VP0002' TO VP-RESULT                           00011380
               ELSE IF VP-CHANNEL NOT = 'T'                             00011390
                   MOVE 'VP0003' TO VP-RESULT                           00011400
               ELSE IF VP-AMOUNT < WS-MIN                               00011410
                    OR VP-AMOUNT > WS-MAX                               00011420
                   MOVE 'VP0004' TO VP-RESULT                           00011430
               ELSE                                                     00011440
                   MOVE WS-RATE TO VP-RATE                              00011450
               END-IF END-IF END-IF                                     00011460
             WHEN 080                                                   00011470
               MOVE 505 TO WS-MIN                                       00011480
               MOVE 43596 TO WS-MAX                                     00011490
               MOVE 0.1997 TO WS-RATE                                   00011500
               IF VP-STATE NOT = 'A'                                    00011510
                   MOVE 'VP0002' TO VP-RESULT                           00011520
               ELSE IF VP-CHANNEL NOT = 'D'                             00011530
                   MOVE 'VP0003' TO VP-RESULT                           00011540
               ELSE IF VP-AMOUNT < WS-MIN                               00011550
                    OR VP-AMOUNT > WS-MAX                               00011560
                   MOVE 'VP0004' TO VP-RESULT                           00011570
               ELSE                                                     00011580
                   MOVE WS-RATE TO VP-RATE                              00011590
               END-IF END-IF END-IF                                     00011600
             WHEN 081                                                   00011610
               MOVE 512 TO WS-MIN                                       00011620
               MOVE 43640 TO WS-MAX                                     00011630
               MOVE 0.2008 TO WS-RATE                                   00011640
               IF VP-STATE NOT = 'A'                                    00011650
                   MOVE 'VP0002' TO VP-RESULT                           00011660
               ELSE IF VP-CHANNEL NOT = 'S'                             00011670
                   MOVE 'VP0003' TO VP-RESULT                           00011680
               ELSE IF VP-AMOUNT < WS-MIN                               00011690
                    OR VP-AMOUNT > WS-MAX                               00011700
                   MOVE 'VP0004' TO VP-RESULT                           00011710
               ELSE                                                     00011720
                   MOVE WS-RATE TO VP-RATE                              00011730
               END-IF END-IF END-IF                                     00011740
             WHEN 082                                                   00011750
               MOVE 519 TO WS-MIN                                       00011760
               MOVE 43684 TO WS-MAX                                     00011770
               MOVE 0.2019 TO WS-RATE                                   00011780
               IF VP-STATE NOT = 'A'                                    00011790
                   MOVE 'VP0002' TO VP-RESULT                           00011800
               ELSE IF VP-CHANNEL NOT = 'T'                             00011810
                   MOVE 'VP0003' TO VP-RESULT                           00011820
               ELSE IF VP-AMOUNT < WS-MIN                               00011830
                    OR VP-AMOUNT > WS-MAX                               00011840
                   MOVE 'VP0004' TO VP-RESULT                           00011850
               ELSE                                                     00011860
                   MOVE WS-RATE TO VP-RATE                              00011870
               END-IF END-IF END-IF                                     00011880
             WHEN 083                                                   00011890
               MOVE 526 TO WS-MIN                                       00011900
               MOVE 43728 TO WS-MAX                                     00011910
               MOVE 0.2030 TO WS-RATE                                   00011920
               IF VP-STATE NOT = 'A'                                    00011930
                   MOVE 'VP0002' TO VP-RESULT                           00011940
               ELSE IF VP-CHANNEL NOT = 'D'                             00011950
                   MOVE 'VP0003' TO VP-RESULT                           00011960
               ELSE IF VP-AMOUNT < WS-MIN                               00011970
                    OR VP-AMOUNT > WS-MAX                               00011980
                   MOVE 'VP0004' TO VP-RESULT                           00011990
               ELSE                                                     00012000
                   MOVE WS-RATE TO VP-RATE                              00012010
               END-IF END-IF END-IF                                     00012020
             WHEN 084                                                   00012030
               MOVE 533 TO WS-MIN                                       00012040
               MOVE 43772 TO WS-MAX                                     00012050
               MOVE 0.2041 TO WS-RATE                                   00012060
               IF VP-STATE NOT = 'A'                                    00012070
                   MOVE 'VP0002' TO VP-RESULT                           00012080
               ELSE IF VP-CHANNEL NOT = 'S'                             00012090
                   MOVE 'VP0003' TO VP-RESULT                           00012100
               ELSE IF VP-AMOUNT < WS-MIN                               00012110
                    OR VP-AMOUNT > WS-MAX                               00012120
                   MOVE 'VP0004' TO VP-RESULT                           00012130
               ELSE                                                     00012140
                   MOVE WS-RATE TO VP-RATE                              00012150
               END-IF END-IF END-IF                                     00012160
             WHEN 085                                                   00012170
               MOVE 540 TO WS-MIN                                       00012180
               MOVE 43816 TO WS-MAX                                     00012190
               MOVE 0.2052 TO WS-RATE                                   00012200
               IF VP-STATE NOT = 'A'                                    00012210
                   MOVE 'VP0002' TO VP-RESULT                           00012220
               ELSE IF VP-CHANNEL NOT = 'T'                             00012230
                   MOVE 'VP0003' TO VP-RESULT                           00012240
               ELSE IF VP-AMOUNT < WS-MIN                               00012250
                    OR VP-AMOUNT > WS-MAX                               00012260
                   MOVE 'VP0004' TO VP-RESULT                           00012270
               ELSE                                                     00012280
                   MOVE WS-RATE TO VP-RATE                              00012290
               END-IF END-IF END-IF                                     00012300
             WHEN 086                                                   00012310
               MOVE 547 TO WS-MIN                                       00012320
               MOVE 43860 TO WS-MAX                                     00012330
               MOVE 0.2063 TO WS-RATE                                   00012340
               IF VP-STATE NOT = 'A'                                    00012350
                   MOVE 'VP0002' TO VP-RESULT                           00012360
               ELSE IF VP-CHANNEL NOT = 'D'                             00012370
                   MOVE 'VP0003' TO VP-RESULT                           00012380
               ELSE IF VP-AMOUNT < WS-MIN                               00012390
                    OR VP-AMOUNT > WS-MAX                               00012400
                   MOVE 'VP0004' TO VP-RESULT                           00012410
               ELSE                                                     00012420
                   MOVE WS-RATE TO VP-RATE                              00012430
               END-IF END-IF END-IF                                     00012440
             WHEN 087                                                   00012450
               MOVE 554 TO WS-MIN                                       00012460
               MOVE 43904 TO WS-MAX                                     00012470
               MOVE 0.2074 TO WS-RATE                                   00012480
               IF VP-STATE NOT = 'A'                                    00012490
                   MOVE 'VP0002' TO VP-RESULT                           00012500
               ELSE IF VP-CHANNEL NOT = 'S'                             00012510
                   MOVE 'VP0003' TO VP-RESULT                           00012520
               ELSE IF VP-AMOUNT < WS-MIN                               00012530
                    OR VP-AMOUNT > WS-MAX                               00012540
                   MOVE 'VP0004' TO VP-RESULT                           00012550
               ELSE                                                     00012560
                   MOVE WS-RATE TO VP-RATE                              00012570
               END-IF END-IF END-IF                                     00012580
             WHEN 088                                                   00012590
               MOVE 561 TO WS-MIN                                       00012600
               MOVE 43948 TO WS-MAX                                     00012610
               MOVE 0.2085 TO WS-RATE                                   00012620
               IF VP-STATE NOT = 'A'                                    00012630
                   MOVE 'VP0002' TO VP-RESULT                           00012640
               ELSE IF VP-CHANNEL NOT = 'T'                             00012650
                   MOVE 'VP0003' TO VP-RESULT                           00012660
               ELSE IF VP-AMOUNT < WS-MIN                               00012670
                    OR VP-AMOUNT > WS-MAX                               00012680
                   MOVE 'VP0004' TO VP-RESULT                           00012690
               ELSE                                                     00012700
                   MOVE WS-RATE TO VP-RATE                              00012710
               END-IF END-IF END-IF                                     00012720
             WHEN 089                                                   00012730
               MOVE 568 TO WS-MIN                                       00012740
               MOVE 43992 TO WS-MAX                                     00012750
               MOVE 0.2096 TO WS-RATE                                   00012760
               IF VP-STATE NOT = 'A'                                    00012770
                   MOVE 'VP0002' TO VP-RESULT                           00012780
               ELSE IF VP-CHANNEL NOT = 'D'                             00012790
                   MOVE 'VP0003' TO VP-RESULT                           00012800
               ELSE IF VP-AMOUNT < WS-MIN                               00012810
                    OR VP-AMOUNT > WS-MAX                               00012820
                   MOVE 'VP0004' TO VP-RESULT                           00012830
               ELSE                                                     00012840
                   MOVE WS-RATE TO VP-RATE                              00012850
               END-IF END-IF END-IF                                     00012860
             WHEN 090                                                   00012870
               MOVE 575 TO WS-MIN                                       00012880
               MOVE 44036 TO WS-MAX                                     00012890
               MOVE 0.2107 TO WS-RATE                                   00012900
               IF VP-STATE NOT = 'A'                                    00012910
                   MOVE 'VP0002' TO VP-RESULT                           00012920
               ELSE IF VP-CHANNEL NOT = 'S'                             00012930
                   MOVE 'VP0003' TO VP-RESULT                           00012940
               ELSE IF VP-AMOUNT < WS-MIN                               00012950
                    OR VP-AMOUNT > WS-MAX                               00012960
                   MOVE 'VP0004' TO VP-RESULT                           00012970
               ELSE                                                     00012980
                   MOVE WS-RATE TO VP-RATE                              00012990
               END-IF END-IF END-IF                                     00013000
             WHEN 091                                                   00013010
               MOVE 582 TO WS-MIN                                       00013020
               MOVE 44080 TO WS-MAX                                     00013030
               MOVE 0.2118 TO WS-RATE                                   00013040
               IF VP-STATE NOT = 'A'                                    00013050
                   MOVE 'VP0002' TO VP-RESULT                           00013060
               ELSE IF VP-CHANNEL NOT = 'T'                             00013070
                   MOVE 'VP0003' TO VP-RESULT                           00013080
               ELSE IF VP-AMOUNT < WS-MIN                               00013090
                    OR VP-AMOUNT > WS-MAX                               00013100
                   MOVE 'VP0004' TO VP-RESULT                           00013110
               ELSE                                                     00013120
                   MOVE WS-RATE TO VP-RATE                              00013130
               END-IF END-IF END-IF                                     00013140
             WHEN 092                                                   00013150
               MOVE 589 TO WS-MIN                                       00013160
               MOVE 44124 TO WS-MAX                                     00013170
               MOVE 0.2129 TO WS-RATE                                   00013180
               IF VP-STATE NOT = 'A'                                    00013190
                   MOVE 'VP0002' TO VP-RESULT                           00013200
               ELSE IF VP-CHANNEL NOT = 'D'                             00013210
                   MOVE 'VP0003' TO VP-RESULT                           00013220
               ELSE IF VP-AMOUNT < WS-MIN                               00013230
                    OR VP-AMOUNT > WS-MAX                               00013240
                   MOVE 'VP0004' TO VP-RESULT                           00013250
               ELSE                                                     00013260
                   MOVE WS-RATE TO VP-RATE                              00013270
               END-IF END-IF END-IF                                     00013280
             WHEN 093                                                   00013290
               MOVE 596 TO WS-MIN                                       00013300
               MOVE 44168 TO WS-MAX                                     00013310
               MOVE 0.2140 TO WS-RATE                                   00013320
               IF VP-STATE NOT = 'A'                                    00013330
                   MOVE 'VP0002' TO VP-RESULT                           00013340
               ELSE IF VP-CHANNEL NOT = 'S'                             00013350
                   MOVE 'VP0003' TO VP-RESULT                           00013360
               ELSE IF VP-AMOUNT < WS-MIN                               00013370
                    OR VP-AMOUNT > WS-MAX                               00013380
                   MOVE 'VP0004' TO VP-RESULT                           00013390
               ELSE                                                     00013400
                   MOVE WS-RATE TO VP-RATE                              00013410
               END-IF END-IF END-IF                                     00013420
             WHEN 094                                                   00013430
               MOVE 603 TO WS-MIN                                       00013440
               MOVE 44212 TO WS-MAX                                     00013450
               MOVE 0.2151 TO WS-RATE                                   00013460
               IF VP-STATE NOT = 'A'                                    00013470
                   MOVE 'VP0002' TO VP-RESULT                           00013480
               ELSE IF VP-CHANNEL NOT = 'T'                             00013490
                   MOVE 'VP0003' TO VP-RESULT                           00013500
               ELSE IF VP-AMOUNT < WS-MIN                               00013510
                    OR VP-AMOUNT > WS-MAX                               00013520
                   MOVE 'VP0004' TO VP-RESULT                           00013530
               ELSE                                                     00013540
                   MOVE WS-RATE TO VP-RATE                              00013550
               END-IF END-IF END-IF                                     00013560
             WHEN 095                                                   00013570
               MOVE 610 TO WS-MIN                                       00013580
               MOVE 44256 TO WS-MAX                                     00013590
               MOVE 0.2162 TO WS-RATE                                   00013600
               IF VP-STATE NOT = 'A'                                    00013610
                   MOVE 'VP0002' TO VP-RESULT                           00013620
               ELSE IF VP-CHANNEL NOT = 'D'                             00013630
                   MOVE 'VP0003' TO VP-RESULT                           00013640
               ELSE IF VP-AMOUNT < WS-MIN                               00013650
                    OR VP-AMOUNT > WS-MAX                               00013660
                   MOVE 'VP0004' TO VP-RESULT                           00013670
               ELSE                                                     00013680
                   MOVE WS-RATE TO VP-RATE                              00013690
               END-IF END-IF END-IF                                     00013700
             WHEN 096                                                   00013710
               MOVE 617 TO WS-MIN                                       00013720
               MOVE 44300 TO WS-MAX                                     00013730
               MOVE 0.2173 TO WS-RATE                                   00013740
               IF VP-STATE NOT = 'A'                                    00013750
                   MOVE 'VP0002' TO VP-RESULT                           00013760
               ELSE IF VP-CHANNEL NOT = 'S'                             00013770
                   MOVE 'VP0003' TO VP-RESULT                           00013780
               ELSE IF VP-AMOUNT < WS-MIN                               00013790
                    OR VP-AMOUNT > WS-MAX                               00013800
                   MOVE 'VP0004' TO VP-RESULT                           00013810
               ELSE                                                     00013820
                   MOVE WS-RATE TO VP-RATE                              00013830
               END-IF END-IF END-IF                                     00013840
             WHEN 097                                                   00013850
               MOVE 624 TO WS-MIN                                       00013860
               MOVE 44344 TO WS-MAX                                     00013870
               MOVE 0.2184 TO WS-RATE                                   00013880
               IF VP-STATE NOT = 'A'                                    00013890
                   MOVE 'VP0002' TO VP-RESULT                           00013900
               ELSE IF VP-CHANNEL NOT = 'T'                             00013910
                   MOVE 'VP0003' TO VP-RESULT                           00013920
               ELSE IF VP-AMOUNT < WS-MIN                               00013930
                    OR VP-AMOUNT > WS-MAX                               00013940
                   MOVE 'VP0004' TO VP-RESULT                           00013950
               ELSE                                                     00013960
                   MOVE WS-RATE TO VP-RATE                              00013970
               END-IF END-IF END-IF                                     00013980
             WHEN 098                                                   00013990
               MOVE 631 TO WS-MIN                                       00014000
               MOVE 44388 TO WS-MAX                                     00014010
               MOVE 0.2195 TO WS-RATE                                   00014020
               IF VP-STATE NOT = 'A'                                    00014030
                   MOVE 'VP0002' TO VP-RESULT                           00014040
               ELSE IF VP-CHANNEL NOT = 'D'                             00014050
                   MOVE 'VP0003' TO VP-RESULT                           00014060
               ELSE IF VP-AMOUNT < WS-MIN                               00014070
                    OR VP-AMOUNT > WS-MAX                               00014080
                   MOVE 'VP0004' TO VP-RESULT                           00014090
               ELSE                                                     00014100
                   MOVE WS-RATE TO VP-RATE                              00014110
               END-IF END-IF END-IF                                     00014120
             WHEN 099                                                   00014130
               MOVE 638 TO WS-MIN                                       00014140
               MOVE 44432 TO WS-MAX                                     00014150
               MOVE 0.2206 TO WS-RATE                                   00014160
               IF VP-STATE NOT = 'A'                                    00014170
                   MOVE 'VP0002' TO VP-RESULT                           00014180
               ELSE IF VP-CHANNEL NOT = 'S'                             00014190
                   MOVE 'VP0003' TO VP-RESULT                           00014200
               ELSE IF VP-AMOUNT < WS-MIN                               00014210
                    OR VP-AMOUNT > WS-MAX                               00014220
                   MOVE 'VP0004' TO VP-RESULT                           00014230
               ELSE                                                     00014240
                   MOVE WS-RATE TO VP-RATE                              00014250
               END-IF END-IF END-IF                                     00014260
             WHEN 100                                                   00014270
               MOVE 645 TO WS-MIN                                       00014280
               MOVE 44476 TO WS-MAX                                     00014290
               MOVE 0.2217 TO WS-RATE                                   00014300
               IF VP-STATE NOT = 'A'                                    00014310
                   MOVE 'VP0002' TO VP-RESULT                           00014320
               ELSE IF VP-CHANNEL NOT = 'T'                             00014330
                   MOVE 'VP0003' TO VP-RESULT                           00014340
               ELSE IF VP-AMOUNT < WS-MIN                               00014350
                    OR VP-AMOUNT > WS-MAX                               00014360
                   MOVE 'VP0004' TO VP-RESULT                           00014370
               ELSE                                                     00014380
                   MOVE WS-RATE TO VP-RATE                              00014390
               END-IF END-IF END-IF                                     00014400
             WHEN 101                                                   00014410
               MOVE 652 TO WS-MIN                                       00014420
               MOVE 44520 TO WS-MAX                                     00014430
               MOVE 0.2228 TO WS-RATE                                   00014440
               IF VP-STATE NOT = 'A'                                    00014450
                   MOVE 'VP0002' TO VP-RESULT                           00014460
               ELSE IF VP-CHANNEL NOT = 'D'                             00014470
                   MOVE 'VP0003' TO VP-RESULT                           00014480
               ELSE IF VP-AMOUNT < WS-MIN                               00014490
                    OR VP-AMOUNT > WS-MAX                               00014500
                   MOVE 'VP0004' TO VP-RESULT                           00014510
               ELSE                                                     00014520
                   MOVE WS-RATE TO VP-RATE                              00014530
               END-IF END-IF END-IF                                     00014540
             WHEN 102                                                   00014550
               MOVE 659 TO WS-MIN                                       00014560
               MOVE 44564 TO WS-MAX                                     00014570
               MOVE 0.2239 TO WS-RATE                                   00014580
               IF VP-STATE NOT = 'A'                                    00014590
                   MOVE 'VP0002' TO VP-RESULT                           00014600
               ELSE IF VP-CHANNEL NOT = 'S'                             00014610
                   MOVE 'VP0003' TO VP-RESULT                           00014620
               ELSE IF VP-AMOUNT < WS-MIN                               00014630
                    OR VP-AMOUNT > WS-MAX                               00014640
                   MOVE 'VP0004' TO VP-RESULT                           00014650
               ELSE                                                     00014660
                   MOVE WS-RATE TO VP-RATE                              00014670
               END-IF END-IF END-IF                                     00014680
             WHEN 103                                                   00014690
               MOVE 666 TO WS-MIN                                       00014700
               MOVE 44608 TO WS-MAX                                     00014710
               MOVE 0.2250 TO WS-RATE                                   00014720
               IF VP-STATE NOT = 'A'                                    00014730
                   MOVE 'VP0002' TO VP-RESULT                           00014740
               ELSE IF VP-CHANNEL NOT = 'T'                             00014750
                   MOVE 'VP0003' TO VP-RESULT                           00014760
               ELSE IF VP-AMOUNT < WS-MIN                               00014770
                    OR VP-AMOUNT > WS-MAX                               00014780
                   MOVE 'VP0004' TO VP-RESULT                           00014790
               ELSE                                                     00014800
                   MOVE WS-RATE TO VP-RATE                              00014810
               END-IF END-IF END-IF                                     00014820
             WHEN 104                                                   00014830
               MOVE 673 TO WS-MIN                                       00014840
               MOVE 44652 TO WS-MAX                                     00014850
               MOVE 0.2261 TO WS-RATE                                   00014860
               IF VP-STATE NOT = 'A'                                    00014870
                   MOVE 'VP0002' TO VP-RESULT                           00014880
               ELSE IF VP-CHANNEL NOT = 'D'                             00014890
                   MOVE 'VP0003' TO VP-RESULT                           00014900
               ELSE IF VP-AMOUNT < WS-MIN                               00014910
                    OR VP-AMOUNT > WS-MAX                               00014920
                   MOVE 'VP0004' TO VP-RESULT                           00014930
               ELSE                                                     00014940
                   MOVE WS-RATE TO VP-RATE                              00014950
               END-IF END-IF END-IF                                     00014960
             WHEN 105                                                   00014970
               MOVE 680 TO WS-MIN                                       00014980
               MOVE 44696 TO WS-MAX                                     00014990
               MOVE 0.2272 TO WS-RATE                                   00015000
               IF VP-STATE NOT = 'A'                                    00015010
                   MOVE 'VP0002' TO VP-RESULT                           00015020
               ELSE IF VP-CHANNEL NOT = 'S'                             00015030
                   MOVE 'VP0003' TO VP-RESULT                           00015040
               ELSE IF VP-AMOUNT < WS-MIN                               00015050
                    OR VP-AMOUNT > WS-MAX                               00015060
                   MOVE 'VP0004' TO VP-RESULT                           00015070
               ELSE                                                     00015080
                   MOVE WS-RATE TO VP-RATE                              00015090
               END-IF END-IF END-IF                                     00015100
             WHEN OTHER                                                 00015110
               MOVE 'VP0006' TO VP-RESULT                               00015120
           END-EVALUATE.                                                00015130
       2000-PARAMETRO.                                                  00015140
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00015150
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00015160
             FROM SYNTH.B1_POLICY                                       00015170
             WHERE POLICY_ID = :VP-POLICY                               00015180
               AND SEGMENT = :VP-SEGMENT                                00015190
           END-EXEC                                                     00015200
           EVALUATE SQLCODE                                             00015210
             WHEN ZERO                                                  00015220
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00015230
                   MOVE 'VP0004' TO VP-RESULT                           00015240
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00015250
             WHEN 100                                                   00015260
               MOVE 'VP0006' TO VP-RESULT                               00015270
             WHEN OTHER                                                 00015280
               MOVE 'VP0007' TO VP-RESULT                               00015290
           END-EVALUATE.                                                00015300
