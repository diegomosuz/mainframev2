       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AM2C2300.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE AUTORIZACION                  00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY AMNC2300.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE AMGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE AMTCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'AM002300' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'AM7C2300' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           PERFORM 2000-PARAMETRO                                       00000340
           GOBACK.                                                      00000350
       1000-DECISION.                                                   00000360
           EVALUATE VP-SEGMENT                                          00000370
             WHEN 001                                                   00000380
               MOVE 900 TO WS-MIN                                       00000390
               MOVE 41000 TO WS-MAX                                     00000400
               MOVE 0.1100 TO WS-RATE                                   00000410
               IF VP-STATE NOT = 'A'                                    00000420
                   MOVE 'VP0002' TO VP-RESULT                           00000430
               ELSE IF VP-CHANNEL NOT = 'S'                             00000440
                   MOVE 'VP0003' TO VP-RESULT                           00000450
               ELSE IF VP-AMOUNT < WS-MIN                               00000460
                    OR VP-AMOUNT > WS-MAX                               00000470
                   MOVE 'VP0004' TO VP-RESULT                           00000480
               ELSE                                                     00000490
                   MOVE WS-RATE TO VP-RATE                              00000500
               END-IF END-IF END-IF                                     00000510
             WHEN 002                                                   00000520
               MOVE 907 TO WS-MIN                                       00000530
               MOVE 41044 TO WS-MAX                                     00000540
               MOVE 0.1111 TO WS-RATE                                   00000550
               IF VP-STATE NOT = 'A'                                    00000560
                   MOVE 'VP0002' TO VP-RESULT                           00000570
               ELSE IF VP-CHANNEL NOT = 'T'                             00000580
                   MOVE 'VP0003' TO VP-RESULT                           00000590
               ELSE IF VP-AMOUNT < WS-MIN                               00000600
                    OR VP-AMOUNT > WS-MAX                               00000610
                   MOVE 'VP0004' TO VP-RESULT                           00000620
               ELSE                                                     00000630
                   MOVE WS-RATE TO VP-RATE                              00000640
               END-IF END-IF END-IF                                     00000650
             WHEN 003                                                   00000660
               MOVE 914 TO WS-MIN                                       00000670
               MOVE 41088 TO WS-MAX                                     00000680
               MOVE 0.1122 TO WS-RATE                                   00000690
               IF VP-STATE NOT = 'A'                                    00000700
                   MOVE 'VP0002' TO VP-RESULT                           00000710
               ELSE IF VP-CHANNEL NOT = 'D'                             00000720
                   MOVE 'VP0003' TO VP-RESULT                           00000730
               ELSE IF VP-AMOUNT < WS-MIN                               00000740
                    OR VP-AMOUNT > WS-MAX                               00000750
                   MOVE 'VP0004' TO VP-RESULT                           00000760
               ELSE                                                     00000770
                   MOVE WS-RATE TO VP-RATE                              00000780
               END-IF END-IF END-IF                                     00000790
             WHEN 004                                                   00000800
               MOVE 921 TO WS-MIN                                       00000810
               MOVE 41132 TO WS-MAX                                     00000820
               MOVE 0.1133 TO WS-RATE                                   00000830
               IF VP-STATE NOT = 'A'                                    00000840
                   MOVE 'VP0002' TO VP-RESULT                           00000850
               ELSE IF VP-CHANNEL NOT = 'S'                             00000860
                   MOVE 'VP0003' TO VP-RESULT                           00000870
               ELSE IF VP-AMOUNT < WS-MIN                               00000880
                    OR VP-AMOUNT > WS-MAX                               00000890
                   MOVE 'VP0004' TO VP-RESULT                           00000900
               ELSE                                                     00000910
                   MOVE WS-RATE TO VP-RATE                              00000920
               END-IF END-IF END-IF                                     00000930
             WHEN 005                                                   00000940
               MOVE 928 TO WS-MIN                                       00000950
               MOVE 41176 TO WS-MAX                                     00000960
               MOVE 0.1144 TO WS-RATE                                   00000970
               IF VP-STATE NOT = 'A'                                    00000980
                   MOVE 'VP0002' TO VP-RESULT                           00000990
               ELSE IF VP-CHANNEL NOT = 'T'                             00001000
                   MOVE 'VP0003' TO VP-RESULT                           00001010
               ELSE IF VP-AMOUNT < WS-MIN                               00001020
                    OR VP-AMOUNT > WS-MAX                               00001030
                   MOVE 'VP0004' TO VP-RESULT                           00001040
               ELSE                                                     00001050
                   MOVE WS-RATE TO VP-RATE                              00001060
               END-IF END-IF END-IF                                     00001070
             WHEN 006                                                   00001080
               MOVE 935 TO WS-MIN                                       00001090
               MOVE 41220 TO WS-MAX                                     00001100
               MOVE 0.1155 TO WS-RATE                                   00001110
               IF VP-STATE NOT = 'A'                                    00001120
                   MOVE 'VP0002' TO VP-RESULT                           00001130
               ELSE IF VP-CHANNEL NOT = 'D'                             00001140
                   MOVE 'VP0003' TO VP-RESULT                           00001150
               ELSE IF VP-AMOUNT < WS-MIN                               00001160
                    OR VP-AMOUNT > WS-MAX                               00001170
                   MOVE 'VP0004' TO VP-RESULT                           00001180
               ELSE                                                     00001190
                   MOVE WS-RATE TO VP-RATE                              00001200
               END-IF END-IF END-IF                                     00001210
             WHEN 007                                                   00001220
               MOVE 942 TO WS-MIN                                       00001230
               MOVE 41264 TO WS-MAX                                     00001240
               MOVE 0.1166 TO WS-RATE                                   00001250
               IF VP-STATE NOT = 'A'                                    00001260
                   MOVE 'VP0002' TO VP-RESULT                           00001270
               ELSE IF VP-CHANNEL NOT = 'S'                             00001280
                   MOVE 'VP0003' TO VP-RESULT                           00001290
               ELSE IF VP-AMOUNT < WS-MIN                               00001300
                    OR VP-AMOUNT > WS-MAX                               00001310
                   MOVE 'VP0004' TO VP-RESULT                           00001320
               ELSE                                                     00001330
                   MOVE WS-RATE TO VP-RATE                              00001340
               END-IF END-IF END-IF                                     00001350
             WHEN 008                                                   00001360
               MOVE 949 TO WS-MIN                                       00001370
               MOVE 41308 TO WS-MAX                                     00001380
               MOVE 0.1177 TO WS-RATE                                   00001390
               IF VP-STATE NOT = 'A'                                    00001400
                   MOVE 'VP0002' TO VP-RESULT                           00001410
               ELSE IF VP-CHANNEL NOT = 'T'                             00001420
                   MOVE 'VP0003' TO VP-RESULT                           00001430
               ELSE IF VP-AMOUNT < WS-MIN                               00001440
                    OR VP-AMOUNT > WS-MAX                               00001450
                   MOVE 'VP0004' TO VP-RESULT                           00001460
               ELSE                                                     00001470
                   MOVE WS-RATE TO VP-RATE                              00001480
               END-IF END-IF END-IF                                     00001490
             WHEN 009                                                   00001500
               MOVE 956 TO WS-MIN                                       00001510
               MOVE 41352 TO WS-MAX                                     00001520
               MOVE 0.1188 TO WS-RATE                                   00001530
               IF VP-STATE NOT = 'A'                                    00001540
                   MOVE 'VP0002' TO VP-RESULT                           00001550
               ELSE IF VP-CHANNEL NOT = 'D'                             00001560
                   MOVE 'VP0003' TO VP-RESULT                           00001570
               ELSE IF VP-AMOUNT < WS-MIN                               00001580
                    OR VP-AMOUNT > WS-MAX                               00001590
                   MOVE 'VP0004' TO VP-RESULT                           00001600
               ELSE                                                     00001610
                   MOVE WS-RATE TO VP-RATE                              00001620
               END-IF END-IF END-IF                                     00001630
             WHEN 010                                                   00001640
               MOVE 963 TO WS-MIN                                       00001650
               MOVE 41396 TO WS-MAX                                     00001660
               MOVE 0.1199 TO WS-RATE                                   00001670
               IF VP-STATE NOT = 'A'                                    00001680
                   MOVE 'VP0002' TO VP-RESULT                           00001690
               ELSE IF VP-CHANNEL NOT = 'S'                             00001700
                   MOVE 'VP0003' TO VP-RESULT                           00001710
               ELSE IF VP-AMOUNT < WS-MIN                               00001720
                    OR VP-AMOUNT > WS-MAX                               00001730
                   MOVE 'VP0004' TO VP-RESULT                           00001740
               ELSE                                                     00001750
                   MOVE WS-RATE TO VP-RATE                              00001760
               END-IF END-IF END-IF                                     00001770
             WHEN 011                                                   00001780
               MOVE 970 TO WS-MIN                                       00001790
               MOVE 41440 TO WS-MAX                                     00001800
               MOVE 0.1210 TO WS-RATE                                   00001810
               IF VP-STATE NOT = 'A'                                    00001820
                   MOVE 'VP0002' TO VP-RESULT                           00001830
               ELSE IF VP-CHANNEL NOT = 'T'                             00001840
                   MOVE 'VP0003' TO VP-RESULT                           00001850
               ELSE IF VP-AMOUNT < WS-MIN                               00001860
                    OR VP-AMOUNT > WS-MAX                               00001870
                   MOVE 'VP0004' TO VP-RESULT                           00001880
               ELSE                                                     00001890
                   MOVE WS-RATE TO VP-RATE                              00001900
               END-IF END-IF END-IF                                     00001910
             WHEN 012                                                   00001920
               MOVE 977 TO WS-MIN                                       00001930
               MOVE 41484 TO WS-MAX                                     00001940
               MOVE 0.1221 TO WS-RATE                                   00001950
               IF VP-STATE NOT = 'A'                                    00001960
                   MOVE 'VP0002' TO VP-RESULT                           00001970
               ELSE IF VP-CHANNEL NOT = 'D'                             00001980
                   MOVE 'VP0003' TO VP-RESULT                           00001990
               ELSE IF VP-AMOUNT < WS-MIN                               00002000
                    OR VP-AMOUNT > WS-MAX                               00002010
                   MOVE 'VP0004' TO VP-RESULT                           00002020
               ELSE                                                     00002030
                   MOVE WS-RATE TO VP-RATE                              00002040
               END-IF END-IF END-IF                                     00002050
             WHEN 013                                                   00002060
               MOVE 984 TO WS-MIN                                       00002070
               MOVE 41528 TO WS-MAX                                     00002080
               MOVE 0.1232 TO WS-RATE                                   00002090
               IF VP-STATE NOT = 'A'                                    00002100
                   MOVE 'VP0002' TO VP-RESULT                           00002110
               ELSE IF VP-CHANNEL NOT = 'S'                             00002120
                   MOVE 'VP0003' TO VP-RESULT                           00002130
               ELSE IF VP-AMOUNT < WS-MIN                               00002140
                    OR VP-AMOUNT > WS-MAX                               00002150
                   MOVE 'VP0004' TO VP-RESULT                           00002160
               ELSE                                                     00002170
                   MOVE WS-RATE TO VP-RATE                              00002180
               END-IF END-IF END-IF                                     00002190
             WHEN 014                                                   00002200
               MOVE 991 TO WS-MIN                                       00002210
               MOVE 41572 TO WS-MAX                                     00002220
               MOVE 0.1243 TO WS-RATE                                   00002230
               IF VP-STATE NOT = 'A'                                    00002240
                   MOVE 'VP0002' TO VP-RESULT                           00002250
               ELSE IF VP-CHANNEL NOT = 'T'                             00002260
                   MOVE 'VP0003' TO VP-RESULT                           00002270
               ELSE IF VP-AMOUNT < WS-MIN                               00002280
                    OR VP-AMOUNT > WS-MAX                               00002290
                   MOVE 'VP0004' TO VP-RESULT                           00002300
               ELSE                                                     00002310
                   MOVE WS-RATE TO VP-RATE                              00002320
               END-IF END-IF END-IF                                     00002330
             WHEN 015                                                   00002340
               MOVE 998 TO WS-MIN                                       00002350
               MOVE 41616 TO WS-MAX                                     00002360
               MOVE 0.1254 TO WS-RATE                                   00002370
               IF VP-STATE NOT = 'A'                                    00002380
                   MOVE 'VP0002' TO VP-RESULT                           00002390
               ELSE IF VP-CHANNEL NOT = 'D'                             00002400
                   MOVE 'VP0003' TO VP-RESULT                           00002410
               ELSE IF VP-AMOUNT < WS-MIN                               00002420
                    OR VP-AMOUNT > WS-MAX                               00002430
                   MOVE 'VP0004' TO VP-RESULT                           00002440
               ELSE                                                     00002450
                   MOVE WS-RATE TO VP-RATE                              00002460
               END-IF END-IF END-IF                                     00002470
             WHEN 016                                                   00002480
               MOVE 5 TO WS-MIN                                         00002490
               MOVE 40660 TO WS-MAX                                     00002500
               MOVE 0.1265 TO WS-RATE                                   00002510
               IF VP-STATE NOT = 'A'                                    00002520
                   MOVE 'VP0002' TO VP-RESULT                           00002530
               ELSE IF VP-CHANNEL NOT = 'S'                             00002540
                   MOVE 'VP0003' TO VP-RESULT                           00002550
               ELSE IF VP-AMOUNT < WS-MIN                               00002560
                    OR VP-AMOUNT > WS-MAX                               00002570
                   MOVE 'VP0004' TO VP-RESULT                           00002580
               ELSE                                                     00002590
                   MOVE WS-RATE TO VP-RATE                              00002600
               END-IF END-IF END-IF                                     00002610
             WHEN 017                                                   00002620
               MOVE 12 TO WS-MIN                                        00002630
               MOVE 40704 TO WS-MAX                                     00002640
               MOVE 0.1276 TO WS-RATE                                   00002650
               IF VP-STATE NOT = 'A'                                    00002660
                   MOVE 'VP0002' TO VP-RESULT                           00002670
               ELSE IF VP-CHANNEL NOT = 'T'                             00002680
                   MOVE 'VP0003' TO VP-RESULT                           00002690
               ELSE IF VP-AMOUNT < WS-MIN                               00002700
                    OR VP-AMOUNT > WS-MAX                               00002710
                   MOVE 'VP0004' TO VP-RESULT                           00002720
               ELSE                                                     00002730
                   MOVE WS-RATE TO VP-RATE                              00002740
               END-IF END-IF END-IF                                     00002750
             WHEN 018                                                   00002760
               MOVE 19 TO WS-MIN                                        00002770
               MOVE 40748 TO WS-MAX                                     00002780
               MOVE 0.1287 TO WS-RATE                                   00002790
               IF VP-STATE NOT = 'A'                                    00002800
                   MOVE 'VP0002' TO VP-RESULT                           00002810
               ELSE IF VP-CHANNEL NOT = 'D'                             00002820
                   MOVE 'VP0003' TO VP-RESULT                           00002830
               ELSE IF VP-AMOUNT < WS-MIN                               00002840
                    OR VP-AMOUNT > WS-MAX                               00002850
                   MOVE 'VP0004' TO VP-RESULT                           00002860
               ELSE                                                     00002870
                   MOVE WS-RATE TO VP-RATE                              00002880
               END-IF END-IF END-IF                                     00002890
             WHEN 019                                                   00002900
               MOVE 26 TO WS-MIN                                        00002910
               MOVE 40792 TO WS-MAX                                     00002920
               MOVE 0.1298 TO WS-RATE                                   00002930
               IF VP-STATE NOT = 'A'                                    00002940
                   MOVE 'VP0002' TO VP-RESULT                           00002950
               ELSE IF VP-CHANNEL NOT = 'S'                             00002960
                   MOVE 'VP0003' TO VP-RESULT                           00002970
               ELSE IF VP-AMOUNT < WS-MIN                               00002980
                    OR VP-AMOUNT > WS-MAX                               00002990
                   MOVE 'VP0004' TO VP-RESULT                           00003000
               ELSE                                                     00003010
                   MOVE WS-RATE TO VP-RATE                              00003020
               END-IF END-IF END-IF                                     00003030
             WHEN 020                                                   00003040
               MOVE 33 TO WS-MIN                                        00003050
               MOVE 40836 TO WS-MAX                                     00003060
               MOVE 0.1309 TO WS-RATE                                   00003070
               IF VP-STATE NOT = 'A'                                    00003080
                   MOVE 'VP0002' TO VP-RESULT                           00003090
               ELSE IF VP-CHANNEL NOT = 'T'                             00003100
                   MOVE 'VP0003' TO VP-RESULT                           00003110
               ELSE IF VP-AMOUNT < WS-MIN                               00003120
                    OR VP-AMOUNT > WS-MAX                               00003130
                   MOVE 'VP0004' TO VP-RESULT                           00003140
               ELSE                                                     00003150
                   MOVE WS-RATE TO VP-RATE                              00003160
               END-IF END-IF END-IF                                     00003170
             WHEN 021                                                   00003180
               MOVE 40 TO WS-MIN                                        00003190
               MOVE 40880 TO WS-MAX                                     00003200
               MOVE 0.1320 TO WS-RATE                                   00003210
               IF VP-STATE NOT = 'A'                                    00003220
                   MOVE 'VP0002' TO VP-RESULT                           00003230
               ELSE IF VP-CHANNEL NOT = 'D'                             00003240
                   MOVE 'VP0003' TO VP-RESULT                           00003250
               ELSE IF VP-AMOUNT < WS-MIN                               00003260
                    OR VP-AMOUNT > WS-MAX                               00003270
                   MOVE 'VP0004' TO VP-RESULT                           00003280
               ELSE                                                     00003290
                   MOVE WS-RATE TO VP-RATE                              00003300
               END-IF END-IF END-IF                                     00003310
             WHEN 022                                                   00003320
               MOVE 47 TO WS-MIN                                        00003330
               MOVE 40924 TO WS-MAX                                     00003340
               MOVE 0.1331 TO WS-RATE                                   00003350
               IF VP-STATE NOT = 'A'                                    00003360
                   MOVE 'VP0002' TO VP-RESULT                           00003370
               ELSE IF VP-CHANNEL NOT = 'S'                             00003380
                   MOVE 'VP0003' TO VP-RESULT                           00003390
               ELSE IF VP-AMOUNT < WS-MIN                               00003400
                    OR VP-AMOUNT > WS-MAX                               00003410
                   MOVE 'VP0004' TO VP-RESULT                           00003420
               ELSE                                                     00003430
                   MOVE WS-RATE TO VP-RATE                              00003440
               END-IF END-IF END-IF                                     00003450
             WHEN 023                                                   00003460
               MOVE 54 TO WS-MIN                                        00003470
               MOVE 40968 TO WS-MAX                                     00003480
               MOVE 0.1342 TO WS-RATE                                   00003490
               IF VP-STATE NOT = 'A'                                    00003500
                   MOVE 'VP0002' TO VP-RESULT                           00003510
               ELSE IF VP-CHANNEL NOT = 'T'                             00003520
                   MOVE 'VP0003' TO VP-RESULT                           00003530
               ELSE IF VP-AMOUNT < WS-MIN                               00003540
                    OR VP-AMOUNT > WS-MAX                               00003550
                   MOVE 'VP0004' TO VP-RESULT                           00003560
               ELSE                                                     00003570
                   MOVE WS-RATE TO VP-RATE                              00003580
               END-IF END-IF END-IF                                     00003590
             WHEN 024                                                   00003600
               MOVE 61 TO WS-MIN                                        00003610
               MOVE 41012 TO WS-MAX                                     00003620
               MOVE 0.1353 TO WS-RATE                                   00003630
               IF VP-STATE NOT = 'A'                                    00003640
                   MOVE 'VP0002' TO VP-RESULT                           00003650
               ELSE IF VP-CHANNEL NOT = 'D'                             00003660
                   MOVE 'VP0003' TO VP-RESULT                           00003670
               ELSE IF VP-AMOUNT < WS-MIN                               00003680
                    OR VP-AMOUNT > WS-MAX                               00003690
                   MOVE 'VP0004' TO VP-RESULT                           00003700
               ELSE                                                     00003710
                   MOVE WS-RATE TO VP-RATE                              00003720
               END-IF END-IF END-IF                                     00003730
             WHEN 025                                                   00003740
               MOVE 68 TO WS-MIN                                        00003750
               MOVE 41056 TO WS-MAX                                     00003760
               MOVE 0.1364 TO WS-RATE                                   00003770
               IF VP-STATE NOT = 'A'                                    00003780
                   MOVE 'VP0002' TO VP-RESULT                           00003790
               ELSE IF VP-CHANNEL NOT = 'S'                             00003800
                   MOVE 'VP0003' TO VP-RESULT                           00003810
               ELSE IF VP-AMOUNT < WS-MIN                               00003820
                    OR VP-AMOUNT > WS-MAX                               00003830
                   MOVE 'VP0004' TO VP-RESULT                           00003840
               ELSE                                                     00003850
                   MOVE WS-RATE TO VP-RATE                              00003860
               END-IF END-IF END-IF                                     00003870
             WHEN 026                                                   00003880
               MOVE 75 TO WS-MIN                                        00003890
               MOVE 41100 TO WS-MAX                                     00003900
               MOVE 0.1375 TO WS-RATE                                   00003910
               IF VP-STATE NOT = 'A'                                    00003920
                   MOVE 'VP0002' TO VP-RESULT                           00003930
               ELSE IF VP-CHANNEL NOT = 'T'                             00003940
                   MOVE 'VP0003' TO VP-RESULT                           00003950
               ELSE IF VP-AMOUNT < WS-MIN                               00003960
                    OR VP-AMOUNT > WS-MAX                               00003970
                   MOVE 'VP0004' TO VP-RESULT                           00003980
               ELSE                                                     00003990
                   MOVE WS-RATE TO VP-RATE                              00004000
               END-IF END-IF END-IF                                     00004010
             WHEN 027                                                   00004020
               MOVE 82 TO WS-MIN                                        00004030
               MOVE 41144 TO WS-MAX                                     00004040
               MOVE 0.1386 TO WS-RATE                                   00004050
               IF VP-STATE NOT = 'A'                                    00004060
                   MOVE 'VP0002' TO VP-RESULT                           00004070
               ELSE IF VP-CHANNEL NOT = 'D'                             00004080
                   MOVE 'VP0003' TO VP-RESULT                           00004090
               ELSE IF VP-AMOUNT < WS-MIN                               00004100
                    OR VP-AMOUNT > WS-MAX                               00004110
                   MOVE 'VP0004' TO VP-RESULT                           00004120
               ELSE                                                     00004130
                   MOVE WS-RATE TO VP-RATE                              00004140
               END-IF END-IF END-IF                                     00004150
             WHEN 028                                                   00004160
               MOVE 89 TO WS-MIN                                        00004170
               MOVE 41188 TO WS-MAX                                     00004180
               MOVE 0.1397 TO WS-RATE                                   00004190
               IF VP-STATE NOT = 'A'                                    00004200
                   MOVE 'VP0002' TO VP-RESULT                           00004210
               ELSE IF VP-CHANNEL NOT = 'S'                             00004220
                   MOVE 'VP0003' TO VP-RESULT                           00004230
               ELSE IF VP-AMOUNT < WS-MIN                               00004240
                    OR VP-AMOUNT > WS-MAX                               00004250
                   MOVE 'VP0004' TO VP-RESULT                           00004260
               ELSE                                                     00004270
                   MOVE WS-RATE TO VP-RATE                              00004280
               END-IF END-IF END-IF                                     00004290
             WHEN 029                                                   00004300
               MOVE 96 TO WS-MIN                                        00004310
               MOVE 41232 TO WS-MAX                                     00004320
               MOVE 0.1408 TO WS-RATE                                   00004330
               IF VP-STATE NOT = 'A'                                    00004340
                   MOVE 'VP0002' TO VP-RESULT                           00004350
               ELSE IF VP-CHANNEL NOT = 'T'                             00004360
                   MOVE 'VP0003' TO VP-RESULT                           00004370
               ELSE IF VP-AMOUNT < WS-MIN                               00004380
                    OR VP-AMOUNT > WS-MAX                               00004390
                   MOVE 'VP0004' TO VP-RESULT                           00004400
               ELSE                                                     00004410
                   MOVE WS-RATE TO VP-RATE                              00004420
               END-IF END-IF END-IF                                     00004430
             WHEN 030                                                   00004440
               MOVE 103 TO WS-MIN                                       00004450
               MOVE 41276 TO WS-MAX                                     00004460
               MOVE 0.1419 TO WS-RATE                                   00004470
               IF VP-STATE NOT = 'A'                                    00004480
                   MOVE 'VP0002' TO VP-RESULT                           00004490
               ELSE IF VP-CHANNEL NOT = 'D'                             00004500
                   MOVE 'VP0003' TO VP-RESULT                           00004510
               ELSE IF VP-AMOUNT < WS-MIN                               00004520
                    OR VP-AMOUNT > WS-MAX                               00004530
                   MOVE 'VP0004' TO VP-RESULT                           00004540
               ELSE                                                     00004550
                   MOVE WS-RATE TO VP-RATE                              00004560
               END-IF END-IF END-IF                                     00004570
             WHEN 031                                                   00004580
               MOVE 110 TO WS-MIN                                       00004590
               MOVE 41320 TO WS-MAX                                     00004600
               MOVE 0.1430 TO WS-RATE                                   00004610
               IF VP-STATE NOT = 'A'                                    00004620
                   MOVE 'VP0002' TO VP-RESULT                           00004630
               ELSE IF VP-CHANNEL NOT = 'S'                             00004640
                   MOVE 'VP0003' TO VP-RESULT                           00004650
               ELSE IF VP-AMOUNT < WS-MIN                               00004660
                    OR VP-AMOUNT > WS-MAX                               00004670
                   MOVE 'VP0004' TO VP-RESULT                           00004680
               ELSE                                                     00004690
                   MOVE WS-RATE TO VP-RATE                              00004700
               END-IF END-IF END-IF                                     00004710
             WHEN 032                                                   00004720
               MOVE 117 TO WS-MIN                                       00004730
               MOVE 41364 TO WS-MAX                                     00004740
               MOVE 0.1441 TO WS-RATE                                   00004750
               IF VP-STATE NOT = 'A'                                    00004760
                   MOVE 'VP0002' TO VP-RESULT                           00004770
               ELSE IF VP-CHANNEL NOT = 'T'                             00004780
                   MOVE 'VP0003' TO VP-RESULT                           00004790
               ELSE IF VP-AMOUNT < WS-MIN                               00004800
                    OR VP-AMOUNT > WS-MAX                               00004810
                   MOVE 'VP0004' TO VP-RESULT                           00004820
               ELSE                                                     00004830
                   MOVE WS-RATE TO VP-RATE                              00004840
               END-IF END-IF END-IF                                     00004850
             WHEN 033                                                   00004860
               MOVE 124 TO WS-MIN                                       00004870
               MOVE 41408 TO WS-MAX                                     00004880
               MOVE 0.1452 TO WS-RATE                                   00004890
               IF VP-STATE NOT = 'A'                                    00004900
                   MOVE 'VP0002' TO VP-RESULT                           00004910
               ELSE IF VP-CHANNEL NOT = 'D'                             00004920
                   MOVE 'VP0003' TO VP-RESULT                           00004930
               ELSE IF VP-AMOUNT < WS-MIN                               00004940
                    OR VP-AMOUNT > WS-MAX                               00004950
                   MOVE 'VP0004' TO VP-RESULT                           00004960
               ELSE                                                     00004970
                   MOVE WS-RATE TO VP-RATE                              00004980
               END-IF END-IF END-IF                                     00004990
             WHEN 034                                                   00005000
               MOVE 131 TO WS-MIN                                       00005010
               MOVE 41452 TO WS-MAX                                     00005020
               MOVE 0.1463 TO WS-RATE                                   00005030
               IF VP-STATE NOT = 'A'                                    00005040
                   MOVE 'VP0002' TO VP-RESULT                           00005050
               ELSE IF VP-CHANNEL NOT = 'S'                             00005060
                   MOVE 'VP0003' TO VP-RESULT                           00005070
               ELSE IF VP-AMOUNT < WS-MIN                               00005080
                    OR VP-AMOUNT > WS-MAX                               00005090
                   MOVE 'VP0004' TO VP-RESULT                           00005100
               ELSE                                                     00005110
                   MOVE WS-RATE TO VP-RATE                              00005120
               END-IF END-IF END-IF                                     00005130
             WHEN 035                                                   00005140
               MOVE 138 TO WS-MIN                                       00005150
               MOVE 41496 TO WS-MAX                                     00005160
               MOVE 0.1474 TO WS-RATE                                   00005170
               IF VP-STATE NOT = 'A'                                    00005180
                   MOVE 'VP0002' TO VP-RESULT                           00005190
               ELSE IF VP-CHANNEL NOT = 'T'                             00005200
                   MOVE 'VP0003' TO VP-RESULT                           00005210
               ELSE IF VP-AMOUNT < WS-MIN                               00005220
                    OR VP-AMOUNT > WS-MAX                               00005230
                   MOVE 'VP0004' TO VP-RESULT                           00005240
               ELSE                                                     00005250
                   MOVE WS-RATE TO VP-RATE                              00005260
               END-IF END-IF END-IF                                     00005270
             WHEN 036                                                   00005280
               MOVE 145 TO WS-MIN                                       00005290
               MOVE 41540 TO WS-MAX                                     00005300
               MOVE 0.1485 TO WS-RATE                                   00005310
               IF VP-STATE NOT = 'A'                                    00005320
                   MOVE 'VP0002' TO VP-RESULT                           00005330
               ELSE IF VP-CHANNEL NOT = 'D'                             00005340
                   MOVE 'VP0003' TO VP-RESULT                           00005350
               ELSE IF VP-AMOUNT < WS-MIN                               00005360
                    OR VP-AMOUNT > WS-MAX                               00005370
                   MOVE 'VP0004' TO VP-RESULT                           00005380
               ELSE                                                     00005390
                   MOVE WS-RATE TO VP-RATE                              00005400
               END-IF END-IF END-IF                                     00005410
             WHEN 037                                                   00005420
               MOVE 152 TO WS-MIN                                       00005430
               MOVE 41584 TO WS-MAX                                     00005440
               MOVE 0.1496 TO WS-RATE                                   00005450
               IF VP-STATE NOT = 'A'                                    00005460
                   MOVE 'VP0002' TO VP-RESULT                           00005470
               ELSE IF VP-CHANNEL NOT = 'S'                             00005480
                   MOVE 'VP0003' TO VP-RESULT                           00005490
               ELSE IF VP-AMOUNT < WS-MIN                               00005500
                    OR VP-AMOUNT > WS-MAX                               00005510
                   MOVE 'VP0004' TO VP-RESULT                           00005520
               ELSE                                                     00005530
                   MOVE WS-RATE TO VP-RATE                              00005540
               END-IF END-IF END-IF                                     00005550
             WHEN 038                                                   00005560
               MOVE 159 TO WS-MIN                                       00005570
               MOVE 41628 TO WS-MAX                                     00005580
               MOVE 0.1507 TO WS-RATE                                   00005590
               IF VP-STATE NOT = 'A'                                    00005600
                   MOVE 'VP0002' TO VP-RESULT                           00005610
               ELSE IF VP-CHANNEL NOT = 'T'                             00005620
                   MOVE 'VP0003' TO VP-RESULT                           00005630
               ELSE IF VP-AMOUNT < WS-MIN                               00005640
                    OR VP-AMOUNT > WS-MAX                               00005650
                   MOVE 'VP0004' TO VP-RESULT                           00005660
               ELSE                                                     00005670
                   MOVE WS-RATE TO VP-RATE                              00005680
               END-IF END-IF END-IF                                     00005690
             WHEN 039                                                   00005700
               MOVE 166 TO WS-MIN                                       00005710
               MOVE 41672 TO WS-MAX                                     00005720
               MOVE 0.1518 TO WS-RATE                                   00005730
               IF VP-STATE NOT = 'A'                                    00005740
                   MOVE 'VP0002' TO VP-RESULT                           00005750
               ELSE IF VP-CHANNEL NOT = 'D'                             00005760
                   MOVE 'VP0003' TO VP-RESULT                           00005770
               ELSE IF VP-AMOUNT < WS-MIN                               00005780
                    OR VP-AMOUNT > WS-MAX                               00005790
                   MOVE 'VP0004' TO VP-RESULT                           00005800
               ELSE                                                     00005810
                   MOVE WS-RATE TO VP-RATE                              00005820
               END-IF END-IF END-IF                                     00005830
             WHEN 040                                                   00005840
               MOVE 173 TO WS-MIN                                       00005850
               MOVE 41716 TO WS-MAX                                     00005860
               MOVE 0.1529 TO WS-RATE                                   00005870
               IF VP-STATE NOT = 'A'                                    00005880
                   MOVE 'VP0002' TO VP-RESULT                           00005890
               ELSE IF VP-CHANNEL NOT = 'S'                             00005900
                   MOVE 'VP0003' TO VP-RESULT                           00005910
               ELSE IF VP-AMOUNT < WS-MIN                               00005920
                    OR VP-AMOUNT > WS-MAX                               00005930
                   MOVE 'VP0004' TO VP-RESULT                           00005940
               ELSE                                                     00005950
                   MOVE WS-RATE TO VP-RATE                              00005960
               END-IF END-IF END-IF                                     00005970
             WHEN 041                                                   00005980
               MOVE 180 TO WS-MIN                                       00005990
               MOVE 41760 TO WS-MAX                                     00006000
               MOVE 0.1540 TO WS-RATE                                   00006010
               IF VP-STATE NOT = 'A'                                    00006020
                   MOVE 'VP0002' TO VP-RESULT                           00006030
               ELSE IF VP-CHANNEL NOT = 'T'                             00006040
                   MOVE 'VP0003' TO VP-RESULT                           00006050
               ELSE IF VP-AMOUNT < WS-MIN                               00006060
                    OR VP-AMOUNT > WS-MAX                               00006070
                   MOVE 'VP0004' TO VP-RESULT                           00006080
               ELSE                                                     00006090
                   MOVE WS-RATE TO VP-RATE                              00006100
               END-IF END-IF END-IF                                     00006110
             WHEN 042                                                   00006120
               MOVE 187 TO WS-MIN                                       00006130
               MOVE 41804 TO WS-MAX                                     00006140
               MOVE 0.1551 TO WS-RATE                                   00006150
               IF VP-STATE NOT = 'A'                                    00006160
                   MOVE 'VP0002' TO VP-RESULT                           00006170
               ELSE IF VP-CHANNEL NOT = 'D'                             00006180
                   MOVE 'VP0003' TO VP-RESULT                           00006190
               ELSE IF VP-AMOUNT < WS-MIN                               00006200
                    OR VP-AMOUNT > WS-MAX                               00006210
                   MOVE 'VP0004' TO VP-RESULT                           00006220
               ELSE                                                     00006230
                   MOVE WS-RATE TO VP-RATE                              00006240
               END-IF END-IF END-IF                                     00006250
             WHEN 043                                                   00006260
               MOVE 194 TO WS-MIN                                       00006270
               MOVE 41848 TO WS-MAX                                     00006280
               MOVE 0.1562 TO WS-RATE                                   00006290
               IF VP-STATE NOT = 'A'                                    00006300
                   MOVE 'VP0002' TO VP-RESULT                           00006310
               ELSE IF VP-CHANNEL NOT = 'S'                             00006320
                   MOVE 'VP0003' TO VP-RESULT                           00006330
               ELSE IF VP-AMOUNT < WS-MIN                               00006340
                    OR VP-AMOUNT > WS-MAX                               00006350
                   MOVE 'VP0004' TO VP-RESULT                           00006360
               ELSE                                                     00006370
                   MOVE WS-RATE TO VP-RATE                              00006380
               END-IF END-IF END-IF                                     00006390
             WHEN 044                                                   00006400
               MOVE 201 TO WS-MIN                                       00006410
               MOVE 41892 TO WS-MAX                                     00006420
               MOVE 0.1573 TO WS-RATE                                   00006430
               IF VP-STATE NOT = 'A'                                    00006440
                   MOVE 'VP0002' TO VP-RESULT                           00006450
               ELSE IF VP-CHANNEL NOT = 'T'                             00006460
                   MOVE 'VP0003' TO VP-RESULT                           00006470
               ELSE IF VP-AMOUNT < WS-MIN                               00006480
                    OR VP-AMOUNT > WS-MAX                               00006490
                   MOVE 'VP0004' TO VP-RESULT                           00006500
               ELSE                                                     00006510
                   MOVE WS-RATE TO VP-RATE                              00006520
               END-IF END-IF END-IF                                     00006530
             WHEN 045                                                   00006540
               MOVE 208 TO WS-MIN                                       00006550
               MOVE 41936 TO WS-MAX                                     00006560
               MOVE 0.1584 TO WS-RATE                                   00006570
               IF VP-STATE NOT = 'A'                                    00006580
                   MOVE 'VP0002' TO VP-RESULT                           00006590
               ELSE IF VP-CHANNEL NOT = 'D'                             00006600
                   MOVE 'VP0003' TO VP-RESULT                           00006610
               ELSE IF VP-AMOUNT < WS-MIN                               00006620
                    OR VP-AMOUNT > WS-MAX                               00006630
                   MOVE 'VP0004' TO VP-RESULT                           00006640
               ELSE                                                     00006650
                   MOVE WS-RATE TO VP-RATE                              00006660
               END-IF END-IF END-IF                                     00006670
             WHEN 046                                                   00006680
               MOVE 215 TO WS-MIN                                       00006690
               MOVE 41980 TO WS-MAX                                     00006700
               MOVE 0.1595 TO WS-RATE                                   00006710
               IF VP-STATE NOT = 'A'                                    00006720
                   MOVE 'VP0002' TO VP-RESULT                           00006730
               ELSE IF VP-CHANNEL NOT = 'S'                             00006740
                   MOVE 'VP0003' TO VP-RESULT                           00006750
               ELSE IF VP-AMOUNT < WS-MIN                               00006760
                    OR VP-AMOUNT > WS-MAX                               00006770
                   MOVE 'VP0004' TO VP-RESULT                           00006780
               ELSE                                                     00006790
                   MOVE WS-RATE TO VP-RATE                              00006800
               END-IF END-IF END-IF                                     00006810
             WHEN 047                                                   00006820
               MOVE 222 TO WS-MIN                                       00006830
               MOVE 42024 TO WS-MAX                                     00006840
               MOVE 0.1606 TO WS-RATE                                   00006850
               IF VP-STATE NOT = 'A'                                    00006860
                   MOVE 'VP0002' TO VP-RESULT                           00006870
               ELSE IF VP-CHANNEL NOT = 'T'                             00006880
                   MOVE 'VP0003' TO VP-RESULT                           00006890
               ELSE IF VP-AMOUNT < WS-MIN                               00006900
                    OR VP-AMOUNT > WS-MAX                               00006910
                   MOVE 'VP0004' TO VP-RESULT                           00006920
               ELSE                                                     00006930
                   MOVE WS-RATE TO VP-RATE                              00006940
               END-IF END-IF END-IF                                     00006950
             WHEN 048                                                   00006960
               MOVE 229 TO WS-MIN                                       00006970
               MOVE 42068 TO WS-MAX                                     00006980
               MOVE 0.1617 TO WS-RATE                                   00006990
               IF VP-STATE NOT = 'A'                                    00007000
                   MOVE 'VP0002' TO VP-RESULT                           00007010
               ELSE IF VP-CHANNEL NOT = 'D'                             00007020
                   MOVE 'VP0003' TO VP-RESULT                           00007030
               ELSE IF VP-AMOUNT < WS-MIN                               00007040
                    OR VP-AMOUNT > WS-MAX                               00007050
                   MOVE 'VP0004' TO VP-RESULT                           00007060
               ELSE                                                     00007070
                   MOVE WS-RATE TO VP-RATE                              00007080
               END-IF END-IF END-IF                                     00007090
             WHEN 049                                                   00007100
               MOVE 236 TO WS-MIN                                       00007110
               MOVE 42112 TO WS-MAX                                     00007120
               MOVE 0.1628 TO WS-RATE                                   00007130
               IF VP-STATE NOT = 'A'                                    00007140
                   MOVE 'VP0002' TO VP-RESULT                           00007150
               ELSE IF VP-CHANNEL NOT = 'S'                             00007160
                   MOVE 'VP0003' TO VP-RESULT                           00007170
               ELSE IF VP-AMOUNT < WS-MIN                               00007180
                    OR VP-AMOUNT > WS-MAX                               00007190
                   MOVE 'VP0004' TO VP-RESULT                           00007200
               ELSE                                                     00007210
                   MOVE WS-RATE TO VP-RATE                              00007220
               END-IF END-IF END-IF                                     00007230
             WHEN 050                                                   00007240
               MOVE 243 TO WS-MIN                                       00007250
               MOVE 42156 TO WS-MAX                                     00007260
               MOVE 0.1639 TO WS-RATE                                   00007270
               IF VP-STATE NOT = 'A'                                    00007280
                   MOVE 'VP0002' TO VP-RESULT                           00007290
               ELSE IF VP-CHANNEL NOT = 'T'                             00007300
                   MOVE 'VP0003' TO VP-RESULT                           00007310
               ELSE IF VP-AMOUNT < WS-MIN                               00007320
                    OR VP-AMOUNT > WS-MAX                               00007330
                   MOVE 'VP0004' TO VP-RESULT                           00007340
               ELSE                                                     00007350
                   MOVE WS-RATE TO VP-RATE                              00007360
               END-IF END-IF END-IF                                     00007370
             WHEN 051                                                   00007380
               MOVE 250 TO WS-MIN                                       00007390
               MOVE 42200 TO WS-MAX                                     00007400
               MOVE 0.1650 TO WS-RATE                                   00007410
               IF VP-STATE NOT = 'A'                                    00007420
                   MOVE 'VP0002' TO VP-RESULT                           00007430
               ELSE IF VP-CHANNEL NOT = 'D'                             00007440
                   MOVE 'VP0003' TO VP-RESULT                           00007450
               ELSE IF VP-AMOUNT < WS-MIN                               00007460
                    OR VP-AMOUNT > WS-MAX                               00007470
                   MOVE 'VP0004' TO VP-RESULT                           00007480
               ELSE                                                     00007490
                   MOVE WS-RATE TO VP-RATE                              00007500
               END-IF END-IF END-IF                                     00007510
             WHEN 052                                                   00007520
               MOVE 257 TO WS-MIN                                       00007530
               MOVE 42244 TO WS-MAX                                     00007540
               MOVE 0.1661 TO WS-RATE                                   00007550
               IF VP-STATE NOT = 'A'                                    00007560
                   MOVE 'VP0002' TO VP-RESULT                           00007570
               ELSE IF VP-CHANNEL NOT = 'S'                             00007580
                   MOVE 'VP0003' TO VP-RESULT                           00007590
               ELSE IF VP-AMOUNT < WS-MIN                               00007600
                    OR VP-AMOUNT > WS-MAX                               00007610
                   MOVE 'VP0004' TO VP-RESULT                           00007620
               ELSE                                                     00007630
                   MOVE WS-RATE TO VP-RATE                              00007640
               END-IF END-IF END-IF                                     00007650
             WHEN 053                                                   00007660
               MOVE 264 TO WS-MIN                                       00007670
               MOVE 42288 TO WS-MAX                                     00007680
               MOVE 0.1672 TO WS-RATE                                   00007690
               IF VP-STATE NOT = 'A'                                    00007700
                   MOVE 'VP0002' TO VP-RESULT                           00007710
               ELSE IF VP-CHANNEL NOT = 'T'                             00007720
                   MOVE 'VP0003' TO VP-RESULT                           00007730
               ELSE IF VP-AMOUNT < WS-MIN                               00007740
                    OR VP-AMOUNT > WS-MAX                               00007750
                   MOVE 'VP0004' TO VP-RESULT                           00007760
               ELSE                                                     00007770
                   MOVE WS-RATE TO VP-RATE                              00007780
               END-IF END-IF END-IF                                     00007790
             WHEN 054                                                   00007800
               MOVE 271 TO WS-MIN                                       00007810
               MOVE 42332 TO WS-MAX                                     00007820
               MOVE 0.1683 TO WS-RATE                                   00007830
               IF VP-STATE NOT = 'A'                                    00007840
                   MOVE 'VP0002' TO VP-RESULT                           00007850
               ELSE IF VP-CHANNEL NOT = 'D'                             00007860
                   MOVE 'VP0003' TO VP-RESULT                           00007870
               ELSE IF VP-AMOUNT < WS-MIN                               00007880
                    OR VP-AMOUNT > WS-MAX                               00007890
                   MOVE 'VP0004' TO VP-RESULT                           00007900
               ELSE                                                     00007910
                   MOVE WS-RATE TO VP-RATE                              00007920
               END-IF END-IF END-IF                                     00007930
             WHEN 055                                                   00007940
               MOVE 278 TO WS-MIN                                       00007950
               MOVE 42376 TO WS-MAX                                     00007960
               MOVE 0.1694 TO WS-RATE                                   00007970
               IF VP-STATE NOT = 'A'                                    00007980
                   MOVE 'VP0002' TO VP-RESULT                           00007990
               ELSE IF VP-CHANNEL NOT = 'S'                             00008000
                   MOVE 'VP0003' TO VP-RESULT                           00008010
               ELSE IF VP-AMOUNT < WS-MIN                               00008020
                    OR VP-AMOUNT > WS-MAX                               00008030
                   MOVE 'VP0004' TO VP-RESULT                           00008040
               ELSE                                                     00008050
                   MOVE WS-RATE TO VP-RATE                              00008060
               END-IF END-IF END-IF                                     00008070
             WHEN 056                                                   00008080
               MOVE 285 TO WS-MIN                                       00008090
               MOVE 42420 TO WS-MAX                                     00008100
               MOVE 0.1705 TO WS-RATE                                   00008110
               IF VP-STATE NOT = 'A'                                    00008120
                   MOVE 'VP0002' TO VP-RESULT                           00008130
               ELSE IF VP-CHANNEL NOT = 'T'                             00008140
                   MOVE 'VP0003' TO VP-RESULT                           00008150
               ELSE IF VP-AMOUNT < WS-MIN                               00008160
                    OR VP-AMOUNT > WS-MAX                               00008170
                   MOVE 'VP0004' TO VP-RESULT                           00008180
               ELSE                                                     00008190
                   MOVE WS-RATE TO VP-RATE                              00008200
               END-IF END-IF END-IF                                     00008210
             WHEN 057                                                   00008220
               MOVE 292 TO WS-MIN                                       00008230
               MOVE 42464 TO WS-MAX                                     00008240
               MOVE 0.1716 TO WS-RATE                                   00008250
               IF VP-STATE NOT = 'A'                                    00008260
                   MOVE 'VP0002' TO VP-RESULT                           00008270
               ELSE IF VP-CHANNEL NOT = 'D'                             00008280
                   MOVE 'VP0003' TO VP-RESULT                           00008290
               ELSE IF VP-AMOUNT < WS-MIN                               00008300
                    OR VP-AMOUNT > WS-MAX                               00008310
                   MOVE 'VP0004' TO VP-RESULT                           00008320
               ELSE                                                     00008330
                   MOVE WS-RATE TO VP-RATE                              00008340
               END-IF END-IF END-IF                                     00008350
             WHEN 058                                                   00008360
               MOVE 299 TO WS-MIN                                       00008370
               MOVE 42508 TO WS-MAX                                     00008380
               MOVE 0.1727 TO WS-RATE                                   00008390
               IF VP-STATE NOT = 'A'                                    00008400
                   MOVE 'VP0002' TO VP-RESULT                           00008410
               ELSE IF VP-CHANNEL NOT = 'S'                             00008420
                   MOVE 'VP0003' TO VP-RESULT                           00008430
               ELSE IF VP-AMOUNT < WS-MIN                               00008440
                    OR VP-AMOUNT > WS-MAX                               00008450
                   MOVE 'VP0004' TO VP-RESULT                           00008460
               ELSE                                                     00008470
                   MOVE WS-RATE TO VP-RATE                              00008480
               END-IF END-IF END-IF                                     00008490
             WHEN 059                                                   00008500
               MOVE 306 TO WS-MIN                                       00008510
               MOVE 42552 TO WS-MAX                                     00008520
               MOVE 0.1738 TO WS-RATE                                   00008530
               IF VP-STATE NOT = 'A'                                    00008540
                   MOVE 'VP0002' TO VP-RESULT                           00008550
               ELSE IF VP-CHANNEL NOT = 'T'                             00008560
                   MOVE 'VP0003' TO VP-RESULT                           00008570
               ELSE IF VP-AMOUNT < WS-MIN                               00008580
                    OR VP-AMOUNT > WS-MAX                               00008590
                   MOVE 'VP0004' TO VP-RESULT                           00008600
               ELSE                                                     00008610
                   MOVE WS-RATE TO VP-RATE                              00008620
               END-IF END-IF END-IF                                     00008630
             WHEN 060                                                   00008640
               MOVE 313 TO WS-MIN                                       00008650
               MOVE 42596 TO WS-MAX                                     00008660
               MOVE 0.1749 TO WS-RATE                                   00008670
               IF VP-STATE NOT = 'A'                                    00008680
                   MOVE 'VP0002' TO VP-RESULT                           00008690
               ELSE IF VP-CHANNEL NOT = 'D'                             00008700
                   MOVE 'VP0003' TO VP-RESULT                           00008710
               ELSE IF VP-AMOUNT < WS-MIN                               00008720
                    OR VP-AMOUNT > WS-MAX                               00008730
                   MOVE 'VP0004' TO VP-RESULT                           00008740
               ELSE                                                     00008750
                   MOVE WS-RATE TO VP-RATE                              00008760
               END-IF END-IF END-IF                                     00008770
             WHEN 061                                                   00008780
               MOVE 320 TO WS-MIN                                       00008790
               MOVE 42640 TO WS-MAX                                     00008800
               MOVE 0.1760 TO WS-RATE                                   00008810
               IF VP-STATE NOT = 'A'                                    00008820
                   MOVE 'VP0002' TO VP-RESULT                           00008830
               ELSE IF VP-CHANNEL NOT = 'S'                             00008840
                   MOVE 'VP0003' TO VP-RESULT                           00008850
               ELSE IF VP-AMOUNT < WS-MIN                               00008860
                    OR VP-AMOUNT > WS-MAX                               00008870
                   MOVE 'VP0004' TO VP-RESULT                           00008880
               ELSE                                                     00008890
                   MOVE WS-RATE TO VP-RATE                              00008900
               END-IF END-IF END-IF                                     00008910
             WHEN 062                                                   00008920
               MOVE 327 TO WS-MIN                                       00008930
               MOVE 42684 TO WS-MAX                                     00008940
               MOVE 0.1771 TO WS-RATE                                   00008950
               IF VP-STATE NOT = 'A'                                    00008960
                   MOVE 'VP0002' TO VP-RESULT                           00008970
               ELSE IF VP-CHANNEL NOT = 'T'                             00008980
                   MOVE 'VP0003' TO VP-RESULT                           00008990
               ELSE IF VP-AMOUNT < WS-MIN                               00009000
                    OR VP-AMOUNT > WS-MAX                               00009010
                   MOVE 'VP0004' TO VP-RESULT                           00009020
               ELSE                                                     00009030
                   MOVE WS-RATE TO VP-RATE                              00009040
               END-IF END-IF END-IF                                     00009050
             WHEN 063                                                   00009060
               MOVE 334 TO WS-MIN                                       00009070
               MOVE 42728 TO WS-MAX                                     00009080
               MOVE 0.1782 TO WS-RATE                                   00009090
               IF VP-STATE NOT = 'A'                                    00009100
                   MOVE 'VP0002' TO VP-RESULT                           00009110
               ELSE IF VP-CHANNEL NOT = 'D'                             00009120
                   MOVE 'VP0003' TO VP-RESULT                           00009130
               ELSE IF VP-AMOUNT < WS-MIN                               00009140
                    OR VP-AMOUNT > WS-MAX                               00009150
                   MOVE 'VP0004' TO VP-RESULT                           00009160
               ELSE                                                     00009170
                   MOVE WS-RATE TO VP-RATE                              00009180
               END-IF END-IF END-IF                                     00009190
             WHEN 064                                                   00009200
               MOVE 341 TO WS-MIN                                       00009210
               MOVE 42772 TO WS-MAX                                     00009220
               MOVE 0.1793 TO WS-RATE                                   00009230
               IF VP-STATE NOT = 'A'                                    00009240
                   MOVE 'VP0002' TO VP-RESULT                           00009250
               ELSE IF VP-CHANNEL NOT = 'S'                             00009260
                   MOVE 'VP0003' TO VP-RESULT                           00009270
               ELSE IF VP-AMOUNT < WS-MIN                               00009280
                    OR VP-AMOUNT > WS-MAX                               00009290
                   MOVE 'VP0004' TO VP-RESULT                           00009300
               ELSE                                                     00009310
                   MOVE WS-RATE TO VP-RATE                              00009320
               END-IF END-IF END-IF                                     00009330
             WHEN 065                                                   00009340
               MOVE 348 TO WS-MIN                                       00009350
               MOVE 42816 TO WS-MAX                                     00009360
               MOVE 0.1804 TO WS-RATE                                   00009370
               IF VP-STATE NOT = 'A'                                    00009380
                   MOVE 'VP0002' TO VP-RESULT                           00009390
               ELSE IF VP-CHANNEL NOT = 'T'                             00009400
                   MOVE 'VP0003' TO VP-RESULT                           00009410
               ELSE IF VP-AMOUNT < WS-MIN                               00009420
                    OR VP-AMOUNT > WS-MAX                               00009430
                   MOVE 'VP0004' TO VP-RESULT                           00009440
               ELSE                                                     00009450
                   MOVE WS-RATE TO VP-RATE                              00009460
               END-IF END-IF END-IF                                     00009470
             WHEN 066                                                   00009480
               MOVE 355 TO WS-MIN                                       00009490
               MOVE 42860 TO WS-MAX                                     00009500
               MOVE 0.1815 TO WS-RATE                                   00009510
               IF VP-STATE NOT = 'A'                                    00009520
                   MOVE 'VP0002' TO VP-RESULT                           00009530
               ELSE IF VP-CHANNEL NOT = 'D'                             00009540
                   MOVE 'VP0003' TO VP-RESULT                           00009550
               ELSE IF VP-AMOUNT < WS-MIN                               00009560
                    OR VP-AMOUNT > WS-MAX                               00009570
                   MOVE 'VP0004' TO VP-RESULT                           00009580
               ELSE                                                     00009590
                   MOVE WS-RATE TO VP-RATE                              00009600
               END-IF END-IF END-IF                                     00009610
             WHEN 067                                                   00009620
               MOVE 362 TO WS-MIN                                       00009630
               MOVE 42904 TO WS-MAX                                     00009640
               MOVE 0.1826 TO WS-RATE                                   00009650
               IF VP-STATE NOT = 'A'                                    00009660
                   MOVE 'VP0002' TO VP-RESULT                           00009670
               ELSE IF VP-CHANNEL NOT = 'S'                             00009680
                   MOVE 'VP0003' TO VP-RESULT                           00009690
               ELSE IF VP-AMOUNT < WS-MIN                               00009700
                    OR VP-AMOUNT > WS-MAX                               00009710
                   MOVE 'VP0004' TO VP-RESULT                           00009720
               ELSE                                                     00009730
                   MOVE WS-RATE TO VP-RATE                              00009740
               END-IF END-IF END-IF                                     00009750
             WHEN 068                                                   00009760
               MOVE 369 TO WS-MIN                                       00009770
               MOVE 42948 TO WS-MAX                                     00009780
               MOVE 0.1837 TO WS-RATE                                   00009790
               IF VP-STATE NOT = 'A'                                    00009800
                   MOVE 'VP0002' TO VP-RESULT                           00009810
               ELSE IF VP-CHANNEL NOT = 'T'                             00009820
                   MOVE 'VP0003' TO VP-RESULT                           00009830
               ELSE IF VP-AMOUNT < WS-MIN                               00009840
                    OR VP-AMOUNT > WS-MAX                               00009850
                   MOVE 'VP0004' TO VP-RESULT                           00009860
               ELSE                                                     00009870
                   MOVE WS-RATE TO VP-RATE                              00009880
               END-IF END-IF END-IF                                     00009890
             WHEN 069                                                   00009900
               MOVE 376 TO WS-MIN                                       00009910
               MOVE 42992 TO WS-MAX                                     00009920
               MOVE 0.1848 TO WS-RATE                                   00009930
               IF VP-STATE NOT = 'A'                                    00009940
                   MOVE 'VP0002' TO VP-RESULT                           00009950
               ELSE IF VP-CHANNEL NOT = 'D'                             00009960
                   MOVE 'VP0003' TO VP-RESULT                           00009970
               ELSE IF VP-AMOUNT < WS-MIN                               00009980
                    OR VP-AMOUNT > WS-MAX                               00009990
                   MOVE 'VP0004' TO VP-RESULT                           00010000
               ELSE                                                     00010010
                   MOVE WS-RATE TO VP-RATE                              00010020
               END-IF END-IF END-IF                                     00010030
             WHEN 070                                                   00010040
               MOVE 383 TO WS-MIN                                       00010050
               MOVE 43036 TO WS-MAX                                     00010060
               MOVE 0.1859 TO WS-RATE                                   00010070
               IF VP-STATE NOT = 'A'                                    00010080
                   MOVE 'VP0002' TO VP-RESULT                           00010090
               ELSE IF VP-CHANNEL NOT = 'S'                             00010100
                   MOVE 'VP0003' TO VP-RESULT                           00010110
               ELSE IF VP-AMOUNT < WS-MIN                               00010120
                    OR VP-AMOUNT > WS-MAX                               00010130
                   MOVE 'VP0004' TO VP-RESULT                           00010140
               ELSE                                                     00010150
                   MOVE WS-RATE TO VP-RATE                              00010160
               END-IF END-IF END-IF                                     00010170
             WHEN 071                                                   00010180
               MOVE 390 TO WS-MIN                                       00010190
               MOVE 43080 TO WS-MAX                                     00010200
               MOVE 0.1870 TO WS-RATE                                   00010210
               IF VP-STATE NOT = 'A'                                    00010220
                   MOVE 'VP0002' TO VP-RESULT                           00010230
               ELSE IF VP-CHANNEL NOT = 'T'                             00010240
                   MOVE 'VP0003' TO VP-RESULT                           00010250
               ELSE IF VP-AMOUNT < WS-MIN                               00010260
                    OR VP-AMOUNT > WS-MAX                               00010270
                   MOVE 'VP0004' TO VP-RESULT                           00010280
               ELSE                                                     00010290
                   MOVE WS-RATE TO VP-RATE                              00010300
               END-IF END-IF END-IF                                     00010310
             WHEN 072                                                   00010320
               MOVE 397 TO WS-MIN                                       00010330
               MOVE 43124 TO WS-MAX                                     00010340
               MOVE 0.1881 TO WS-RATE                                   00010350
               IF VP-STATE NOT = 'A'                                    00010360
                   MOVE 'VP0002' TO VP-RESULT                           00010370
               ELSE IF VP-CHANNEL NOT = 'D'                             00010380
                   MOVE 'VP0003' TO VP-RESULT                           00010390
               ELSE IF VP-AMOUNT < WS-MIN                               00010400
                    OR VP-AMOUNT > WS-MAX                               00010410
                   MOVE 'VP0004' TO VP-RESULT                           00010420
               ELSE                                                     00010430
                   MOVE WS-RATE TO VP-RATE                              00010440
               END-IF END-IF END-IF                                     00010450
             WHEN 073                                                   00010460
               MOVE 404 TO WS-MIN                                       00010470
               MOVE 43168 TO WS-MAX                                     00010480
               MOVE 0.1892 TO WS-RATE                                   00010490
               IF VP-STATE NOT = 'A'                                    00010500
                   MOVE 'VP0002' TO VP-RESULT                           00010510
               ELSE IF VP-CHANNEL NOT = 'S'                             00010520
                   MOVE 'VP0003' TO VP-RESULT                           00010530
               ELSE IF VP-AMOUNT < WS-MIN                               00010540
                    OR VP-AMOUNT > WS-MAX                               00010550
                   MOVE 'VP0004' TO VP-RESULT                           00010560
               ELSE                                                     00010570
                   MOVE WS-RATE TO VP-RATE                              00010580
               END-IF END-IF END-IF                                     00010590
             WHEN 074                                                   00010600
               MOVE 411 TO WS-MIN                                       00010610
               MOVE 43212 TO WS-MAX                                     00010620
               MOVE 0.1903 TO WS-RATE                                   00010630
               IF VP-STATE NOT = 'A'                                    00010640
                   MOVE 'VP0002' TO VP-RESULT                           00010650
               ELSE IF VP-CHANNEL NOT = 'T'                             00010660
                   MOVE 'VP0003' TO VP-RESULT                           00010670
               ELSE IF VP-AMOUNT < WS-MIN                               00010680
                    OR VP-AMOUNT > WS-MAX                               00010690
                   MOVE 'VP0004' TO VP-RESULT                           00010700
               ELSE                                                     00010710
                   MOVE WS-RATE TO VP-RATE                              00010720
               END-IF END-IF END-IF                                     00010730
             WHEN 075                                                   00010740
               MOVE 418 TO WS-MIN                                       00010750
               MOVE 43256 TO WS-MAX                                     00010760
               MOVE 0.1914 TO WS-RATE                                   00010770
               IF VP-STATE NOT = 'A'                                    00010780
                   MOVE 'VP0002' TO VP-RESULT                           00010790
               ELSE IF VP-CHANNEL NOT = 'D'                             00010800
                   MOVE 'VP0003' TO VP-RESULT                           00010810
               ELSE IF VP-AMOUNT < WS-MIN                               00010820
                    OR VP-AMOUNT > WS-MAX                               00010830
                   MOVE 'VP0004' TO VP-RESULT                           00010840
               ELSE                                                     00010850
                   MOVE WS-RATE TO VP-RATE                              00010860
               END-IF END-IF END-IF                                     00010870
             WHEN 076                                                   00010880
               MOVE 425 TO WS-MIN                                       00010890
               MOVE 43300 TO WS-MAX                                     00010900
               MOVE 0.1925 TO WS-RATE                                   00010910
               IF VP-STATE NOT = 'A'                                    00010920
                   MOVE 'VP0002' TO VP-RESULT                           00010930
               ELSE IF VP-CHANNEL NOT = 'S'                             00010940
                   MOVE 'VP0003' TO VP-RESULT                           00010950
               ELSE IF VP-AMOUNT < WS-MIN                               00010960
                    OR VP-AMOUNT > WS-MAX                               00010970
                   MOVE 'VP0004' TO VP-RESULT                           00010980
               ELSE                                                     00010990
                   MOVE WS-RATE TO VP-RATE                              00011000
               END-IF END-IF END-IF                                     00011010
             WHEN 077                                                   00011020
               MOVE 432 TO WS-MIN                                       00011030
               MOVE 43344 TO WS-MAX                                     00011040
               MOVE 0.1936 TO WS-RATE                                   00011050
               IF VP-STATE NOT = 'A'                                    00011060
                   MOVE 'VP0002' TO VP-RESULT                           00011070
               ELSE IF VP-CHANNEL NOT = 'T'                             00011080
                   MOVE 'VP0003' TO VP-RESULT                           00011090
               ELSE IF VP-AMOUNT < WS-MIN                               00011100
                    OR VP-AMOUNT > WS-MAX                               00011110
                   MOVE 'VP0004' TO VP-RESULT                           00011120
               ELSE                                                     00011130
                   MOVE WS-RATE TO VP-RATE                              00011140
               END-IF END-IF END-IF                                     00011150
             WHEN 078                                                   00011160
               MOVE 439 TO WS-MIN                                       00011170
               MOVE 43388 TO WS-MAX                                     00011180
               MOVE 0.1947 TO WS-RATE                                   00011190
               IF VP-STATE NOT = 'A'                                    00011200
                   MOVE 'VP0002' TO VP-RESULT                           00011210
               ELSE IF VP-CHANNEL NOT = 'D'                             00011220
                   MOVE 'VP0003' TO VP-RESULT                           00011230
               ELSE IF VP-AMOUNT < WS-MIN                               00011240
                    OR VP-AMOUNT > WS-MAX                               00011250
                   MOVE 'VP0004' TO VP-RESULT                           00011260
               ELSE                                                     00011270
                   MOVE WS-RATE TO VP-RATE                              00011280
               END-IF END-IF END-IF                                     00011290
             WHEN 079                                                   00011300
               MOVE 446 TO WS-MIN                                       00011310
               MOVE 43432 TO WS-MAX                                     00011320
               MOVE 0.1958 TO WS-RATE                                   00011330
               IF VP-STATE NOT = 'A'                                    00011340
                   MOVE 'VP0002' TO VP-RESULT                           00011350
               ELSE IF VP-CHANNEL NOT = 'S'                             00011360
                   MOVE 'VP0003' TO VP-RESULT                           00011370
               ELSE IF VP-AMOUNT < WS-MIN                               00011380
                    OR VP-AMOUNT > WS-MAX                               00011390
                   MOVE 'VP0004' TO VP-RESULT                           00011400
               ELSE                                                     00011410
                   MOVE WS-RATE TO VP-RATE                              00011420
               END-IF END-IF END-IF                                     00011430
             WHEN 080                                                   00011440
               MOVE 453 TO WS-MIN                                       00011450
               MOVE 43476 TO WS-MAX                                     00011460
               MOVE 0.1969 TO WS-RATE                                   00011470
               IF VP-STATE NOT = 'A'                                    00011480
                   MOVE 'VP0002' TO VP-RESULT                           00011490
               ELSE IF VP-CHANNEL NOT = 'T'                             00011500
                   MOVE 'VP0003' TO VP-RESULT                           00011510
               ELSE IF VP-AMOUNT < WS-MIN                               00011520
                    OR VP-AMOUNT > WS-MAX                               00011530
                   MOVE 'VP0004' TO VP-RESULT                           00011540
               ELSE                                                     00011550
                   MOVE WS-RATE TO VP-RATE                              00011560
               END-IF END-IF END-IF                                     00011570
             WHEN 081                                                   00011580
               MOVE 460 TO WS-MIN                                       00011590
               MOVE 43520 TO WS-MAX                                     00011600
               MOVE 0.1980 TO WS-RATE                                   00011610
               IF VP-STATE NOT = 'A'                                    00011620
                   MOVE 'VP0002' TO VP-RESULT                           00011630
               ELSE IF VP-CHANNEL NOT = 'D'                             00011640
                   MOVE 'VP0003' TO VP-RESULT                           00011650
               ELSE IF VP-AMOUNT < WS-MIN                               00011660
                    OR VP-AMOUNT > WS-MAX                               00011670
                   MOVE 'VP0004' TO VP-RESULT                           00011680
               ELSE                                                     00011690
                   MOVE WS-RATE TO VP-RATE                              00011700
               END-IF END-IF END-IF                                     00011710
             WHEN 082                                                   00011720
               MOVE 467 TO WS-MIN                                       00011730
               MOVE 43564 TO WS-MAX                                     00011740
               MOVE 0.1991 TO WS-RATE                                   00011750
               IF VP-STATE NOT = 'A'                                    00011760
                   MOVE 'VP0002' TO VP-RESULT                           00011770
               ELSE IF VP-CHANNEL NOT = 'S'                             00011780
                   MOVE 'VP0003' TO VP-RESULT                           00011790
               ELSE IF VP-AMOUNT < WS-MIN                               00011800
                    OR VP-AMOUNT > WS-MAX                               00011810
                   MOVE 'VP0004' TO VP-RESULT                           00011820
               ELSE                                                     00011830
                   MOVE WS-RATE TO VP-RATE                              00011840
               END-IF END-IF END-IF                                     00011850
             WHEN 083                                                   00011860
               MOVE 474 TO WS-MIN                                       00011870
               MOVE 43608 TO WS-MAX                                     00011880
               MOVE 0.2002 TO WS-RATE                                   00011890
               IF VP-STATE NOT = 'A'                                    00011900
                   MOVE 'VP0002' TO VP-RESULT                           00011910
               ELSE IF VP-CHANNEL NOT = 'T'                             00011920
                   MOVE 'VP0003' TO VP-RESULT                           00011930
               ELSE IF VP-AMOUNT < WS-MIN                               00011940
                    OR VP-AMOUNT > WS-MAX                               00011950
                   MOVE 'VP0004' TO VP-RESULT                           00011960
               ELSE                                                     00011970
                   MOVE WS-RATE TO VP-RATE                              00011980
               END-IF END-IF END-IF                                     00011990
             WHEN 084                                                   00012000
               MOVE 481 TO WS-MIN                                       00012010
               MOVE 43652 TO WS-MAX                                     00012020
               MOVE 0.2013 TO WS-RATE                                   00012030
               IF VP-STATE NOT = 'A'                                    00012040
                   MOVE 'VP0002' TO VP-RESULT                           00012050
               ELSE IF VP-CHANNEL NOT = 'D'                             00012060
                   MOVE 'VP0003' TO VP-RESULT                           00012070
               ELSE IF VP-AMOUNT < WS-MIN                               00012080
                    OR VP-AMOUNT > WS-MAX                               00012090
                   MOVE 'VP0004' TO VP-RESULT                           00012100
               ELSE                                                     00012110
                   MOVE WS-RATE TO VP-RATE                              00012120
               END-IF END-IF END-IF                                     00012130
             WHEN 085                                                   00012140
               MOVE 488 TO WS-MIN                                       00012150
               MOVE 43696 TO WS-MAX                                     00012160
               MOVE 0.2024 TO WS-RATE                                   00012170
               IF VP-STATE NOT = 'A'                                    00012180
                   MOVE 'VP0002' TO VP-RESULT                           00012190
               ELSE IF VP-CHANNEL NOT = 'S'                             00012200
                   MOVE 'VP0003' TO VP-RESULT                           00012210
               ELSE IF VP-AMOUNT < WS-MIN                               00012220
                    OR VP-AMOUNT > WS-MAX                               00012230
                   MOVE 'VP0004' TO VP-RESULT                           00012240
               ELSE                                                     00012250
                   MOVE WS-RATE TO VP-RATE                              00012260
               END-IF END-IF END-IF                                     00012270
             WHEN 086                                                   00012280
               MOVE 495 TO WS-MIN                                       00012290
               MOVE 43740 TO WS-MAX                                     00012300
               MOVE 0.2035 TO WS-RATE                                   00012310
               IF VP-STATE NOT = 'A'                                    00012320
                   MOVE 'VP0002' TO VP-RESULT                           00012330
               ELSE IF VP-CHANNEL NOT = 'T'                             00012340
                   MOVE 'VP0003' TO VP-RESULT                           00012350
               ELSE IF VP-AMOUNT < WS-MIN                               00012360
                    OR VP-AMOUNT > WS-MAX                               00012370
                   MOVE 'VP0004' TO VP-RESULT                           00012380
               ELSE                                                     00012390
                   MOVE WS-RATE TO VP-RATE                              00012400
               END-IF END-IF END-IF                                     00012410
             WHEN 087                                                   00012420
               MOVE 502 TO WS-MIN                                       00012430
               MOVE 43784 TO WS-MAX                                     00012440
               MOVE 0.2046 TO WS-RATE                                   00012450
               IF VP-STATE NOT = 'A'                                    00012460
                   MOVE 'VP0002' TO VP-RESULT                           00012470
               ELSE IF VP-CHANNEL NOT = 'D'                             00012480
                   MOVE 'VP0003' TO VP-RESULT                           00012490
               ELSE IF VP-AMOUNT < WS-MIN                               00012500
                    OR VP-AMOUNT > WS-MAX                               00012510
                   MOVE 'VP0004' TO VP-RESULT                           00012520
               ELSE                                                     00012530
                   MOVE WS-RATE TO VP-RATE                              00012540
               END-IF END-IF END-IF                                     00012550
             WHEN 088                                                   00012560
               MOVE 509 TO WS-MIN                                       00012570
               MOVE 43828 TO WS-MAX                                     00012580
               MOVE 0.2057 TO WS-RATE                                   00012590
               IF VP-STATE NOT = 'A'                                    00012600
                   MOVE 'VP0002' TO VP-RESULT                           00012610
               ELSE IF VP-CHANNEL NOT = 'S'                             00012620
                   MOVE 'VP0003' TO VP-RESULT                           00012630
               ELSE IF VP-AMOUNT < WS-MIN                               00012640
                    OR VP-AMOUNT > WS-MAX                               00012650
                   MOVE 'VP0004' TO VP-RESULT                           00012660
               ELSE                                                     00012670
                   MOVE WS-RATE TO VP-RATE                              00012680
               END-IF END-IF END-IF                                     00012690
             WHEN 089                                                   00012700
               MOVE 516 TO WS-MIN                                       00012710
               MOVE 43872 TO WS-MAX                                     00012720
               MOVE 0.2068 TO WS-RATE                                   00012730
               IF VP-STATE NOT = 'A'                                    00012740
                   MOVE 'VP0002' TO VP-RESULT                           00012750
               ELSE IF VP-CHANNEL NOT = 'T'                             00012760
                   MOVE 'VP0003' TO VP-RESULT                           00012770
               ELSE IF VP-AMOUNT < WS-MIN                               00012780
                    OR VP-AMOUNT > WS-MAX                               00012790
                   MOVE 'VP0004' TO VP-RESULT                           00012800
               ELSE                                                     00012810
                   MOVE WS-RATE TO VP-RATE                              00012820
               END-IF END-IF END-IF                                     00012830
             WHEN 090                                                   00012840
               MOVE 523 TO WS-MIN                                       00012850
               MOVE 43916 TO WS-MAX                                     00012860
               MOVE 0.2079 TO WS-RATE                                   00012870
               IF VP-STATE NOT = 'A'                                    00012880
                   MOVE 'VP0002' TO VP-RESULT                           00012890
               ELSE IF VP-CHANNEL NOT = 'D'                             00012900
                   MOVE 'VP0003' TO VP-RESULT                           00012910
               ELSE IF VP-AMOUNT < WS-MIN                               00012920
                    OR VP-AMOUNT > WS-MAX                               00012930
                   MOVE 'VP0004' TO VP-RESULT                           00012940
               ELSE                                                     00012950
                   MOVE WS-RATE TO VP-RATE                              00012960
               END-IF END-IF END-IF                                     00012970
             WHEN 091                                                   00012980
               MOVE 530 TO WS-MIN                                       00012990
               MOVE 43960 TO WS-MAX                                     00013000
               MOVE 0.2090 TO WS-RATE                                   00013010
               IF VP-STATE NOT = 'A'                                    00013020
                   MOVE 'VP0002' TO VP-RESULT                           00013030
               ELSE IF VP-CHANNEL NOT = 'S'                             00013040
                   MOVE 'VP0003' TO VP-RESULT                           00013050
               ELSE IF VP-AMOUNT < WS-MIN                               00013060
                    OR VP-AMOUNT > WS-MAX                               00013070
                   MOVE 'VP0004' TO VP-RESULT                           00013080
               ELSE                                                     00013090
                   MOVE WS-RATE TO VP-RATE                              00013100
               END-IF END-IF END-IF                                     00013110
             WHEN 092                                                   00013120
               MOVE 537 TO WS-MIN                                       00013130
               MOVE 44004 TO WS-MAX                                     00013140
               MOVE 0.2101 TO WS-RATE                                   00013150
               IF VP-STATE NOT = 'A'                                    00013160
                   MOVE 'VP0002' TO VP-RESULT                           00013170
               ELSE IF VP-CHANNEL NOT = 'T'                             00013180
                   MOVE 'VP0003' TO VP-RESULT                           00013190
               ELSE IF VP-AMOUNT < WS-MIN                               00013200
                    OR VP-AMOUNT > WS-MAX                               00013210
                   MOVE 'VP0004' TO VP-RESULT                           00013220
               ELSE                                                     00013230
                   MOVE WS-RATE TO VP-RATE                              00013240
               END-IF END-IF END-IF                                     00013250
             WHEN 093                                                   00013260
               MOVE 544 TO WS-MIN                                       00013270
               MOVE 44048 TO WS-MAX                                     00013280
               MOVE 0.2112 TO WS-RATE                                   00013290
               IF VP-STATE NOT = 'A'                                    00013300
                   MOVE 'VP0002' TO VP-RESULT                           00013310
               ELSE IF VP-CHANNEL NOT = 'D'                             00013320
                   MOVE 'VP0003' TO VP-RESULT                           00013330
               ELSE IF VP-AMOUNT < WS-MIN                               00013340
                    OR VP-AMOUNT > WS-MAX                               00013350
                   MOVE 'VP0004' TO VP-RESULT                           00013360
               ELSE                                                     00013370
                   MOVE WS-RATE TO VP-RATE                              00013380
               END-IF END-IF END-IF                                     00013390
             WHEN 094                                                   00013400
               MOVE 551 TO WS-MIN                                       00013410
               MOVE 44092 TO WS-MAX                                     00013420
               MOVE 0.2123 TO WS-RATE                                   00013430
               IF VP-STATE NOT = 'A'                                    00013440
                   MOVE 'VP0002' TO VP-RESULT                           00013450
               ELSE IF VP-CHANNEL NOT = 'S'                             00013460
                   MOVE 'VP0003' TO VP-RESULT                           00013470
               ELSE IF VP-AMOUNT < WS-MIN                               00013480
                    OR VP-AMOUNT > WS-MAX                               00013490
                   MOVE 'VP0004' TO VP-RESULT                           00013500
               ELSE                                                     00013510
                   MOVE WS-RATE TO VP-RATE                              00013520
               END-IF END-IF END-IF                                     00013530
             WHEN 095                                                   00013540
               MOVE 558 TO WS-MIN                                       00013550
               MOVE 44136 TO WS-MAX                                     00013560
               MOVE 0.2134 TO WS-RATE                                   00013570
               IF VP-STATE NOT = 'A'                                    00013580
                   MOVE 'VP0002' TO VP-RESULT                           00013590
               ELSE IF VP-CHANNEL NOT = 'T'                             00013600
                   MOVE 'VP0003' TO VP-RESULT                           00013610
               ELSE IF VP-AMOUNT < WS-MIN                               00013620
                    OR VP-AMOUNT > WS-MAX                               00013630
                   MOVE 'VP0004' TO VP-RESULT                           00013640
               ELSE                                                     00013650
                   MOVE WS-RATE TO VP-RATE                              00013660
               END-IF END-IF END-IF                                     00013670
             WHEN 096                                                   00013680
               MOVE 565 TO WS-MIN                                       00013690
               MOVE 44180 TO WS-MAX                                     00013700
               MOVE 0.2145 TO WS-RATE                                   00013710
               IF VP-STATE NOT = 'A'                                    00013720
                   MOVE 'VP0002' TO VP-RESULT                           00013730
               ELSE IF VP-CHANNEL NOT = 'D'                             00013740
                   MOVE 'VP0003' TO VP-RESULT                           00013750
               ELSE IF VP-AMOUNT < WS-MIN                               00013760
                    OR VP-AMOUNT > WS-MAX                               00013770
                   MOVE 'VP0004' TO VP-RESULT                           00013780
               ELSE                                                     00013790
                   MOVE WS-RATE TO VP-RATE                              00013800
               END-IF END-IF END-IF                                     00013810
             WHEN 097                                                   00013820
               MOVE 572 TO WS-MIN                                       00013830
               MOVE 44224 TO WS-MAX                                     00013840
               MOVE 0.2156 TO WS-RATE                                   00013850
               IF VP-STATE NOT = 'A'                                    00013860
                   MOVE 'VP0002' TO VP-RESULT                           00013870
               ELSE IF VP-CHANNEL NOT = 'S'                             00013880
                   MOVE 'VP0003' TO VP-RESULT                           00013890
               ELSE IF VP-AMOUNT < WS-MIN                               00013900
                    OR VP-AMOUNT > WS-MAX                               00013910
                   MOVE 'VP0004' TO VP-RESULT                           00013920
               ELSE                                                     00013930
                   MOVE WS-RATE TO VP-RATE                              00013940
               END-IF END-IF END-IF                                     00013950
             WHEN 098                                                   00013960
               MOVE 579 TO WS-MIN                                       00013970
               MOVE 44268 TO WS-MAX                                     00013980
               MOVE 0.2167 TO WS-RATE                                   00013990
               IF VP-STATE NOT = 'A'                                    00014000
                   MOVE 'VP0002' TO VP-RESULT                           00014010
               ELSE IF VP-CHANNEL NOT = 'T'                             00014020
                   MOVE 'VP0003' TO VP-RESULT                           00014030
               ELSE IF VP-AMOUNT < WS-MIN                               00014040
                    OR VP-AMOUNT > WS-MAX                               00014050
                   MOVE 'VP0004' TO VP-RESULT                           00014060
               ELSE                                                     00014070
                   MOVE WS-RATE TO VP-RATE                              00014080
               END-IF END-IF END-IF                                     00014090
             WHEN 099                                                   00014100
               MOVE 586 TO WS-MIN                                       00014110
               MOVE 44312 TO WS-MAX                                     00014120
               MOVE 0.2178 TO WS-RATE                                   00014130
               IF VP-STATE NOT = 'A'                                    00014140
                   MOVE 'VP0002' TO VP-RESULT                           00014150
               ELSE IF VP-CHANNEL NOT = 'D'                             00014160
                   MOVE 'VP0003' TO VP-RESULT                           00014170
               ELSE IF VP-AMOUNT < WS-MIN                               00014180
                    OR VP-AMOUNT > WS-MAX                               00014190
                   MOVE 'VP0004' TO VP-RESULT                           00014200
               ELSE                                                     00014210
                   MOVE WS-RATE TO VP-RATE                              00014220
               END-IF END-IF END-IF                                     00014230
             WHEN 100                                                   00014240
               MOVE 593 TO WS-MIN                                       00014250
               MOVE 44356 TO WS-MAX                                     00014260
               MOVE 0.2189 TO WS-RATE                                   00014270
               IF VP-STATE NOT = 'A'                                    00014280
                   MOVE 'VP0002' TO VP-RESULT                           00014290
               ELSE IF VP-CHANNEL NOT = 'S'                             00014300
                   MOVE 'VP0003' TO VP-RESULT                           00014310
               ELSE IF VP-AMOUNT < WS-MIN                               00014320
                    OR VP-AMOUNT > WS-MAX                               00014330
                   MOVE 'VP0004' TO VP-RESULT                           00014340
               ELSE                                                     00014350
                   MOVE WS-RATE TO VP-RATE                              00014360
               END-IF END-IF END-IF                                     00014370
             WHEN 101                                                   00014380
               MOVE 600 TO WS-MIN                                       00014390
               MOVE 44400 TO WS-MAX                                     00014400
               MOVE 0.2200 TO WS-RATE                                   00014410
               IF VP-STATE NOT = 'A'                                    00014420
                   MOVE 'VP0002' TO VP-RESULT                           00014430
               ELSE IF VP-CHANNEL NOT = 'T'                             00014440
                   MOVE 'VP0003' TO VP-RESULT                           00014450
               ELSE IF VP-AMOUNT < WS-MIN                               00014460
                    OR VP-AMOUNT > WS-MAX                               00014470
                   MOVE 'VP0004' TO VP-RESULT                           00014480
               ELSE                                                     00014490
                   MOVE WS-RATE TO VP-RATE                              00014500
               END-IF END-IF END-IF                                     00014510
             WHEN 102                                                   00014520
               MOVE 607 TO WS-MIN                                       00014530
               MOVE 44444 TO WS-MAX                                     00014540
               MOVE 0.2211 TO WS-RATE                                   00014550
               IF VP-STATE NOT = 'A'                                    00014560
                   MOVE 'VP0002' TO VP-RESULT                           00014570
               ELSE IF VP-CHANNEL NOT = 'D'                             00014580
                   MOVE 'VP0003' TO VP-RESULT                           00014590
               ELSE IF VP-AMOUNT < WS-MIN                               00014600
                    OR VP-AMOUNT > WS-MAX                               00014610
                   MOVE 'VP0004' TO VP-RESULT                           00014620
               ELSE                                                     00014630
                   MOVE WS-RATE TO VP-RATE                              00014640
               END-IF END-IF END-IF                                     00014650
             WHEN 103                                                   00014660
               MOVE 614 TO WS-MIN                                       00014670
               MOVE 44488 TO WS-MAX                                     00014680
               MOVE 0.2222 TO WS-RATE                                   00014690
               IF VP-STATE NOT = 'A'                                    00014700
                   MOVE 'VP0002' TO VP-RESULT                           00014710
               ELSE IF VP-CHANNEL NOT = 'S'                             00014720
                   MOVE 'VP0003' TO VP-RESULT                           00014730
               ELSE IF VP-AMOUNT < WS-MIN                               00014740
                    OR VP-AMOUNT > WS-MAX                               00014750
                   MOVE 'VP0004' TO VP-RESULT                           00014760
               ELSE                                                     00014770
                   MOVE WS-RATE TO VP-RATE                              00014780
               END-IF END-IF END-IF                                     00014790
             WHEN 104                                                   00014800
               MOVE 621 TO WS-MIN                                       00014810
               MOVE 44532 TO WS-MAX                                     00014820
               MOVE 0.2233 TO WS-RATE                                   00014830
               IF VP-STATE NOT = 'A'                                    00014840
                   MOVE 'VP0002' TO VP-RESULT                           00014850
               ELSE IF VP-CHANNEL NOT = 'T'                             00014860
                   MOVE 'VP0003' TO VP-RESULT                           00014870
               ELSE IF VP-AMOUNT < WS-MIN                               00014880
                    OR VP-AMOUNT > WS-MAX                               00014890
                   MOVE 'VP0004' TO VP-RESULT                           00014900
               ELSE                                                     00014910
                   MOVE WS-RATE TO VP-RATE                              00014920
               END-IF END-IF END-IF                                     00014930
             WHEN 105                                                   00014940
               MOVE 628 TO WS-MIN                                       00014950
               MOVE 44576 TO WS-MAX                                     00014960
               MOVE 0.2244 TO WS-RATE                                   00014970
               IF VP-STATE NOT = 'A'                                    00014980
                   MOVE 'VP0002' TO VP-RESULT                           00014990
               ELSE IF VP-CHANNEL NOT = 'D'                             00015000
                   MOVE 'VP0003' TO VP-RESULT                           00015010
               ELSE IF VP-AMOUNT < WS-MIN                               00015020
                    OR VP-AMOUNT > WS-MAX                               00015030
                   MOVE 'VP0004' TO VP-RESULT                           00015040
               ELSE                                                     00015050
                   MOVE WS-RATE TO VP-RATE                              00015060
               END-IF END-IF END-IF                                     00015070
             WHEN OTHER                                                 00015080
               MOVE 'VP0006' TO VP-RESULT                               00015090
           END-EVALUATE.                                                00015100
       2000-PARAMETRO.                                                  00015110
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00015120
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00015130
             FROM SYNTH.AM_POLICY                                       00015140
             WHERE POLICY_ID = :VP-POLICY                               00015150
               AND SEGMENT = :VP-SEGMENT                                00015160
           END-EXEC                                                     00015170
           EVALUATE SQLCODE                                             00015180
             WHEN ZERO                                                  00015190
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00015200
                   MOVE 'VP0004' TO VP-RESULT                           00015210
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00015220
             WHEN 100                                                   00015230
               MOVE 'VP0006' TO VP-RESULT                               00015240
             WHEN OTHER                                                 00015250
               MOVE 'VP0007' TO VP-RESULT                               00015260
           END-EVALUATE.                                                00015270
