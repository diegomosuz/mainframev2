       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AM4C2292.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE AUTORIZACION                  00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY AMNC2292.                                                   00000120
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
               MOVE 'AM002292' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'AM9C2292' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           CALL 'BG4C0900' USING DFHCOMMAREA                            00000340
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000350
           PERFORM 2000-PARAMETRO                                       00000360
           GOBACK.                                                      00000370
       1000-DECISION.                                                   00000380
           EVALUATE VP-SEGMENT                                          00000390
             WHEN 001                                                   00000400
               MOVE 796 TO WS-MIN                                       00000410
               MOVE 40760 TO WS-MAX                                     00000420
               MOVE 0.1044 TO WS-RATE                                   00000430
               IF VP-STATE NOT = 'A'                                    00000440
                   MOVE 'VP0002' TO VP-RESULT                           00000450
               ELSE IF VP-CHANNEL NOT = 'T'                             00000460
                   MOVE 'VP0003' TO VP-RESULT                           00000470
               ELSE IF VP-AMOUNT < WS-MIN                               00000480
                    OR VP-AMOUNT > WS-MAX                               00000490
                   MOVE 'VP0004' TO VP-RESULT                           00000500
               ELSE                                                     00000510
                   MOVE WS-RATE TO VP-RATE                              00000520
               END-IF END-IF END-IF                                     00000530
             WHEN 002                                                   00000540
               MOVE 803 TO WS-MIN                                       00000550
               MOVE 40804 TO WS-MAX                                     00000560
               MOVE 0.1055 TO WS-RATE                                   00000570
               IF VP-STATE NOT = 'A'                                    00000580
                   MOVE 'VP0002' TO VP-RESULT                           00000590
               ELSE IF VP-CHANNEL NOT = 'D'                             00000600
                   MOVE 'VP0003' TO VP-RESULT                           00000610
               ELSE IF VP-AMOUNT < WS-MIN                               00000620
                    OR VP-AMOUNT > WS-MAX                               00000630
                   MOVE 'VP0004' TO VP-RESULT                           00000640
               ELSE                                                     00000650
                   MOVE WS-RATE TO VP-RATE                              00000660
               END-IF END-IF END-IF                                     00000670
             WHEN 003                                                   00000680
               MOVE 810 TO WS-MIN                                       00000690
               MOVE 40848 TO WS-MAX                                     00000700
               MOVE 0.1066 TO WS-RATE                                   00000710
               IF VP-STATE NOT = 'A'                                    00000720
                   MOVE 'VP0002' TO VP-RESULT                           00000730
               ELSE IF VP-CHANNEL NOT = 'S'                             00000740
                   MOVE 'VP0003' TO VP-RESULT                           00000750
               ELSE IF VP-AMOUNT < WS-MIN                               00000760
                    OR VP-AMOUNT > WS-MAX                               00000770
                   MOVE 'VP0004' TO VP-RESULT                           00000780
               ELSE                                                     00000790
                   MOVE WS-RATE TO VP-RATE                              00000800
               END-IF END-IF END-IF                                     00000810
             WHEN 004                                                   00000820
               MOVE 817 TO WS-MIN                                       00000830
               MOVE 40892 TO WS-MAX                                     00000840
               MOVE 0.1077 TO WS-RATE                                   00000850
               IF VP-STATE NOT = 'A'                                    00000860
                   MOVE 'VP0002' TO VP-RESULT                           00000870
               ELSE IF VP-CHANNEL NOT = 'T'                             00000880
                   MOVE 'VP0003' TO VP-RESULT                           00000890
               ELSE IF VP-AMOUNT < WS-MIN                               00000900
                    OR VP-AMOUNT > WS-MAX                               00000910
                   MOVE 'VP0004' TO VP-RESULT                           00000920
               ELSE                                                     00000930
                   MOVE WS-RATE TO VP-RATE                              00000940
               END-IF END-IF END-IF                                     00000950
             WHEN 005                                                   00000960
               MOVE 824 TO WS-MIN                                       00000970
               MOVE 40936 TO WS-MAX                                     00000980
               MOVE 0.1088 TO WS-RATE                                   00000990
               IF VP-STATE NOT = 'A'                                    00001000
                   MOVE 'VP0002' TO VP-RESULT                           00001010
               ELSE IF VP-CHANNEL NOT = 'D'                             00001020
                   MOVE 'VP0003' TO VP-RESULT                           00001030
               ELSE IF VP-AMOUNT < WS-MIN                               00001040
                    OR VP-AMOUNT > WS-MAX                               00001050
                   MOVE 'VP0004' TO VP-RESULT                           00001060
               ELSE                                                     00001070
                   MOVE WS-RATE TO VP-RATE                              00001080
               END-IF END-IF END-IF                                     00001090
             WHEN 006                                                   00001100
               MOVE 831 TO WS-MIN                                       00001110
               MOVE 40980 TO WS-MAX                                     00001120
               MOVE 0.1099 TO WS-RATE                                   00001130
               IF VP-STATE NOT = 'A'                                    00001140
                   MOVE 'VP0002' TO VP-RESULT                           00001150
               ELSE IF VP-CHANNEL NOT = 'S'                             00001160
                   MOVE 'VP0003' TO VP-RESULT                           00001170
               ELSE IF VP-AMOUNT < WS-MIN                               00001180
                    OR VP-AMOUNT > WS-MAX                               00001190
                   MOVE 'VP0004' TO VP-RESULT                           00001200
               ELSE                                                     00001210
                   MOVE WS-RATE TO VP-RATE                              00001220
               END-IF END-IF END-IF                                     00001230
             WHEN 007                                                   00001240
               MOVE 838 TO WS-MIN                                       00001250
               MOVE 41024 TO WS-MAX                                     00001260
               MOVE 0.1110 TO WS-RATE                                   00001270
               IF VP-STATE NOT = 'A'                                    00001280
                   MOVE 'VP0002' TO VP-RESULT                           00001290
               ELSE IF VP-CHANNEL NOT = 'T'                             00001300
                   MOVE 'VP0003' TO VP-RESULT                           00001310
               ELSE IF VP-AMOUNT < WS-MIN                               00001320
                    OR VP-AMOUNT > WS-MAX                               00001330
                   MOVE 'VP0004' TO VP-RESULT                           00001340
               ELSE                                                     00001350
                   MOVE WS-RATE TO VP-RATE                              00001360
               END-IF END-IF END-IF                                     00001370
             WHEN 008                                                   00001380
               MOVE 845 TO WS-MIN                                       00001390
               MOVE 41068 TO WS-MAX                                     00001400
               MOVE 0.1121 TO WS-RATE                                   00001410
               IF VP-STATE NOT = 'A'                                    00001420
                   MOVE 'VP0002' TO VP-RESULT                           00001430
               ELSE IF VP-CHANNEL NOT = 'D'                             00001440
                   MOVE 'VP0003' TO VP-RESULT                           00001450
               ELSE IF VP-AMOUNT < WS-MIN                               00001460
                    OR VP-AMOUNT > WS-MAX                               00001470
                   MOVE 'VP0004' TO VP-RESULT                           00001480
               ELSE                                                     00001490
                   MOVE WS-RATE TO VP-RATE                              00001500
               END-IF END-IF END-IF                                     00001510
             WHEN 009                                                   00001520
               MOVE 852 TO WS-MIN                                       00001530
               MOVE 41112 TO WS-MAX                                     00001540
               MOVE 0.1132 TO WS-RATE                                   00001550
               IF VP-STATE NOT = 'A'                                    00001560
                   MOVE 'VP0002' TO VP-RESULT                           00001570
               ELSE IF VP-CHANNEL NOT = 'S'                             00001580
                   MOVE 'VP0003' TO VP-RESULT                           00001590
               ELSE IF VP-AMOUNT < WS-MIN                               00001600
                    OR VP-AMOUNT > WS-MAX                               00001610
                   MOVE 'VP0004' TO VP-RESULT                           00001620
               ELSE                                                     00001630
                   MOVE WS-RATE TO VP-RATE                              00001640
               END-IF END-IF END-IF                                     00001650
             WHEN 010                                                   00001660
               MOVE 859 TO WS-MIN                                       00001670
               MOVE 41156 TO WS-MAX                                     00001680
               MOVE 0.1143 TO WS-RATE                                   00001690
               IF VP-STATE NOT = 'A'                                    00001700
                   MOVE 'VP0002' TO VP-RESULT                           00001710
               ELSE IF VP-CHANNEL NOT = 'T'                             00001720
                   MOVE 'VP0003' TO VP-RESULT                           00001730
               ELSE IF VP-AMOUNT < WS-MIN                               00001740
                    OR VP-AMOUNT > WS-MAX                               00001750
                   MOVE 'VP0004' TO VP-RESULT                           00001760
               ELSE                                                     00001770
                   MOVE WS-RATE TO VP-RATE                              00001780
               END-IF END-IF END-IF                                     00001790
             WHEN 011                                                   00001800
               MOVE 866 TO WS-MIN                                       00001810
               MOVE 41200 TO WS-MAX                                     00001820
               MOVE 0.1154 TO WS-RATE                                   00001830
               IF VP-STATE NOT = 'A'                                    00001840
                   MOVE 'VP0002' TO VP-RESULT                           00001850
               ELSE IF VP-CHANNEL NOT = 'D'                             00001860
                   MOVE 'VP0003' TO VP-RESULT                           00001870
               ELSE IF VP-AMOUNT < WS-MIN                               00001880
                    OR VP-AMOUNT > WS-MAX                               00001890
                   MOVE 'VP0004' TO VP-RESULT                           00001900
               ELSE                                                     00001910
                   MOVE WS-RATE TO VP-RATE                              00001920
               END-IF END-IF END-IF                                     00001930
             WHEN 012                                                   00001940
               MOVE 873 TO WS-MIN                                       00001950
               MOVE 41244 TO WS-MAX                                     00001960
               MOVE 0.1165 TO WS-RATE                                   00001970
               IF VP-STATE NOT = 'A'                                    00001980
                   MOVE 'VP0002' TO VP-RESULT                           00001990
               ELSE IF VP-CHANNEL NOT = 'S'                             00002000
                   MOVE 'VP0003' TO VP-RESULT                           00002010
               ELSE IF VP-AMOUNT < WS-MIN                               00002020
                    OR VP-AMOUNT > WS-MAX                               00002030
                   MOVE 'VP0004' TO VP-RESULT                           00002040
               ELSE                                                     00002050
                   MOVE WS-RATE TO VP-RATE                              00002060
               END-IF END-IF END-IF                                     00002070
             WHEN 013                                                   00002080
               MOVE 880 TO WS-MIN                                       00002090
               MOVE 41288 TO WS-MAX                                     00002100
               MOVE 0.1176 TO WS-RATE                                   00002110
               IF VP-STATE NOT = 'A'                                    00002120
                   MOVE 'VP0002' TO VP-RESULT                           00002130
               ELSE IF VP-CHANNEL NOT = 'T'                             00002140
                   MOVE 'VP0003' TO VP-RESULT                           00002150
               ELSE IF VP-AMOUNT < WS-MIN                               00002160
                    OR VP-AMOUNT > WS-MAX                               00002170
                   MOVE 'VP0004' TO VP-RESULT                           00002180
               ELSE                                                     00002190
                   MOVE WS-RATE TO VP-RATE                              00002200
               END-IF END-IF END-IF                                     00002210
             WHEN 014                                                   00002220
               MOVE 887 TO WS-MIN                                       00002230
               MOVE 41332 TO WS-MAX                                     00002240
               MOVE 0.1187 TO WS-RATE                                   00002250
               IF VP-STATE NOT = 'A'                                    00002260
                   MOVE 'VP0002' TO VP-RESULT                           00002270
               ELSE IF VP-CHANNEL NOT = 'D'                             00002280
                   MOVE 'VP0003' TO VP-RESULT                           00002290
               ELSE IF VP-AMOUNT < WS-MIN                               00002300
                    OR VP-AMOUNT > WS-MAX                               00002310
                   MOVE 'VP0004' TO VP-RESULT                           00002320
               ELSE                                                     00002330
                   MOVE WS-RATE TO VP-RATE                              00002340
               END-IF END-IF END-IF                                     00002350
             WHEN 015                                                   00002360
               MOVE 894 TO WS-MIN                                       00002370
               MOVE 41376 TO WS-MAX                                     00002380
               MOVE 0.1198 TO WS-RATE                                   00002390
               IF VP-STATE NOT = 'A'                                    00002400
                   MOVE 'VP0002' TO VP-RESULT                           00002410
               ELSE IF VP-CHANNEL NOT = 'S'                             00002420
                   MOVE 'VP0003' TO VP-RESULT                           00002430
               ELSE IF VP-AMOUNT < WS-MIN                               00002440
                    OR VP-AMOUNT > WS-MAX                               00002450
                   MOVE 'VP0004' TO VP-RESULT                           00002460
               ELSE                                                     00002470
                   MOVE WS-RATE TO VP-RATE                              00002480
               END-IF END-IF END-IF                                     00002490
             WHEN 016                                                   00002500
               MOVE 901 TO WS-MIN                                       00002510
               MOVE 41420 TO WS-MAX                                     00002520
               MOVE 0.1209 TO WS-RATE                                   00002530
               IF VP-STATE NOT = 'A'                                    00002540
                   MOVE 'VP0002' TO VP-RESULT                           00002550
               ELSE IF VP-CHANNEL NOT = 'T'                             00002560
                   MOVE 'VP0003' TO VP-RESULT                           00002570
               ELSE IF VP-AMOUNT < WS-MIN                               00002580
                    OR VP-AMOUNT > WS-MAX                               00002590
                   MOVE 'VP0004' TO VP-RESULT                           00002600
               ELSE                                                     00002610
                   MOVE WS-RATE TO VP-RATE                              00002620
               END-IF END-IF END-IF                                     00002630
             WHEN 017                                                   00002640
               MOVE 908 TO WS-MIN                                       00002650
               MOVE 41464 TO WS-MAX                                     00002660
               MOVE 0.1220 TO WS-RATE                                   00002670
               IF VP-STATE NOT = 'A'                                    00002680
                   MOVE 'VP0002' TO VP-RESULT                           00002690
               ELSE IF VP-CHANNEL NOT = 'D'                             00002700
                   MOVE 'VP0003' TO VP-RESULT                           00002710
               ELSE IF VP-AMOUNT < WS-MIN                               00002720
                    OR VP-AMOUNT > WS-MAX                               00002730
                   MOVE 'VP0004' TO VP-RESULT                           00002740
               ELSE                                                     00002750
                   MOVE WS-RATE TO VP-RATE                              00002760
               END-IF END-IF END-IF                                     00002770
             WHEN 018                                                   00002780
               MOVE 915 TO WS-MIN                                       00002790
               MOVE 41508 TO WS-MAX                                     00002800
               MOVE 0.1231 TO WS-RATE                                   00002810
               IF VP-STATE NOT = 'A'                                    00002820
                   MOVE 'VP0002' TO VP-RESULT                           00002830
               ELSE IF VP-CHANNEL NOT = 'S'                             00002840
                   MOVE 'VP0003' TO VP-RESULT                           00002850
               ELSE IF VP-AMOUNT < WS-MIN                               00002860
                    OR VP-AMOUNT > WS-MAX                               00002870
                   MOVE 'VP0004' TO VP-RESULT                           00002880
               ELSE                                                     00002890
                   MOVE WS-RATE TO VP-RATE                              00002900
               END-IF END-IF END-IF                                     00002910
             WHEN 019                                                   00002920
               MOVE 922 TO WS-MIN                                       00002930
               MOVE 41552 TO WS-MAX                                     00002940
               MOVE 0.1242 TO WS-RATE                                   00002950
               IF VP-STATE NOT = 'A'                                    00002960
                   MOVE 'VP0002' TO VP-RESULT                           00002970
               ELSE IF VP-CHANNEL NOT = 'T'                             00002980
                   MOVE 'VP0003' TO VP-RESULT                           00002990
               ELSE IF VP-AMOUNT < WS-MIN                               00003000
                    OR VP-AMOUNT > WS-MAX                               00003010
                   MOVE 'VP0004' TO VP-RESULT                           00003020
               ELSE                                                     00003030
                   MOVE WS-RATE TO VP-RATE                              00003040
               END-IF END-IF END-IF                                     00003050
             WHEN 020                                                   00003060
               MOVE 929 TO WS-MIN                                       00003070
               MOVE 41596 TO WS-MAX                                     00003080
               MOVE 0.1253 TO WS-RATE                                   00003090
               IF VP-STATE NOT = 'A'                                    00003100
                   MOVE 'VP0002' TO VP-RESULT                           00003110
               ELSE IF VP-CHANNEL NOT = 'D'                             00003120
                   MOVE 'VP0003' TO VP-RESULT                           00003130
               ELSE IF VP-AMOUNT < WS-MIN                               00003140
                    OR VP-AMOUNT > WS-MAX                               00003150
                   MOVE 'VP0004' TO VP-RESULT                           00003160
               ELSE                                                     00003170
                   MOVE WS-RATE TO VP-RATE                              00003180
               END-IF END-IF END-IF                                     00003190
             WHEN 021                                                   00003200
               MOVE 936 TO WS-MIN                                       00003210
               MOVE 41640 TO WS-MAX                                     00003220
               MOVE 0.1264 TO WS-RATE                                   00003230
               IF VP-STATE NOT = 'A'                                    00003240
                   MOVE 'VP0002' TO VP-RESULT                           00003250
               ELSE IF VP-CHANNEL NOT = 'S'                             00003260
                   MOVE 'VP0003' TO VP-RESULT                           00003270
               ELSE IF VP-AMOUNT < WS-MIN                               00003280
                    OR VP-AMOUNT > WS-MAX                               00003290
                   MOVE 'VP0004' TO VP-RESULT                           00003300
               ELSE                                                     00003310
                   MOVE WS-RATE TO VP-RATE                              00003320
               END-IF END-IF END-IF                                     00003330
             WHEN 022                                                   00003340
               MOVE 943 TO WS-MIN                                       00003350
               MOVE 41684 TO WS-MAX                                     00003360
               MOVE 0.1275 TO WS-RATE                                   00003370
               IF VP-STATE NOT = 'A'                                    00003380
                   MOVE 'VP0002' TO VP-RESULT                           00003390
               ELSE IF VP-CHANNEL NOT = 'T'                             00003400
                   MOVE 'VP0003' TO VP-RESULT                           00003410
               ELSE IF VP-AMOUNT < WS-MIN                               00003420
                    OR VP-AMOUNT > WS-MAX                               00003430
                   MOVE 'VP0004' TO VP-RESULT                           00003440
               ELSE                                                     00003450
                   MOVE WS-RATE TO VP-RATE                              00003460
               END-IF END-IF END-IF                                     00003470
             WHEN 023                                                   00003480
               MOVE 950 TO WS-MIN                                       00003490
               MOVE 41728 TO WS-MAX                                     00003500
               MOVE 0.1286 TO WS-RATE                                   00003510
               IF VP-STATE NOT = 'A'                                    00003520
                   MOVE 'VP0002' TO VP-RESULT                           00003530
               ELSE IF VP-CHANNEL NOT = 'D'                             00003540
                   MOVE 'VP0003' TO VP-RESULT                           00003550
               ELSE IF VP-AMOUNT < WS-MIN                               00003560
                    OR VP-AMOUNT > WS-MAX                               00003570
                   MOVE 'VP0004' TO VP-RESULT                           00003580
               ELSE                                                     00003590
                   MOVE WS-RATE TO VP-RATE                              00003600
               END-IF END-IF END-IF                                     00003610
             WHEN 024                                                   00003620
               MOVE 957 TO WS-MIN                                       00003630
               MOVE 41772 TO WS-MAX                                     00003640
               MOVE 0.1297 TO WS-RATE                                   00003650
               IF VP-STATE NOT = 'A'                                    00003660
                   MOVE 'VP0002' TO VP-RESULT                           00003670
               ELSE IF VP-CHANNEL NOT = 'S'                             00003680
                   MOVE 'VP0003' TO VP-RESULT                           00003690
               ELSE IF VP-AMOUNT < WS-MIN                               00003700
                    OR VP-AMOUNT > WS-MAX                               00003710
                   MOVE 'VP0004' TO VP-RESULT                           00003720
               ELSE                                                     00003730
                   MOVE WS-RATE TO VP-RATE                              00003740
               END-IF END-IF END-IF                                     00003750
             WHEN 025                                                   00003760
               MOVE 964 TO WS-MIN                                       00003770
               MOVE 41816 TO WS-MAX                                     00003780
               MOVE 0.1308 TO WS-RATE                                   00003790
               IF VP-STATE NOT = 'A'                                    00003800
                   MOVE 'VP0002' TO VP-RESULT                           00003810
               ELSE IF VP-CHANNEL NOT = 'T'                             00003820
                   MOVE 'VP0003' TO VP-RESULT                           00003830
               ELSE IF VP-AMOUNT < WS-MIN                               00003840
                    OR VP-AMOUNT > WS-MAX                               00003850
                   MOVE 'VP0004' TO VP-RESULT                           00003860
               ELSE                                                     00003870
                   MOVE WS-RATE TO VP-RATE                              00003880
               END-IF END-IF END-IF                                     00003890
             WHEN 026                                                   00003900
               MOVE 971 TO WS-MIN                                       00003910
               MOVE 41860 TO WS-MAX                                     00003920
               MOVE 0.1319 TO WS-RATE                                   00003930
               IF VP-STATE NOT = 'A'                                    00003940
                   MOVE 'VP0002' TO VP-RESULT                           00003950
               ELSE IF VP-CHANNEL NOT = 'D'                             00003960
                   MOVE 'VP0003' TO VP-RESULT                           00003970
               ELSE IF VP-AMOUNT < WS-MIN                               00003980
                    OR VP-AMOUNT > WS-MAX                               00003990
                   MOVE 'VP0004' TO VP-RESULT                           00004000
               ELSE                                                     00004010
                   MOVE WS-RATE TO VP-RATE                              00004020
               END-IF END-IF END-IF                                     00004030
             WHEN 027                                                   00004040
               MOVE 978 TO WS-MIN                                       00004050
               MOVE 41904 TO WS-MAX                                     00004060
               MOVE 0.1330 TO WS-RATE                                   00004070
               IF VP-STATE NOT = 'A'                                    00004080
                   MOVE 'VP0002' TO VP-RESULT                           00004090
               ELSE IF VP-CHANNEL NOT = 'S'                             00004100
                   MOVE 'VP0003' TO VP-RESULT                           00004110
               ELSE IF VP-AMOUNT < WS-MIN                               00004120
                    OR VP-AMOUNT > WS-MAX                               00004130
                   MOVE 'VP0004' TO VP-RESULT                           00004140
               ELSE                                                     00004150
                   MOVE WS-RATE TO VP-RATE                              00004160
               END-IF END-IF END-IF                                     00004170
             WHEN 028                                                   00004180
               MOVE 985 TO WS-MIN                                       00004190
               MOVE 41948 TO WS-MAX                                     00004200
               MOVE 0.1341 TO WS-RATE                                   00004210
               IF VP-STATE NOT = 'A'                                    00004220
                   MOVE 'VP0002' TO VP-RESULT                           00004230
               ELSE IF VP-CHANNEL NOT = 'T'                             00004240
                   MOVE 'VP0003' TO VP-RESULT                           00004250
               ELSE IF VP-AMOUNT < WS-MIN                               00004260
                    OR VP-AMOUNT > WS-MAX                               00004270
                   MOVE 'VP0004' TO VP-RESULT                           00004280
               ELSE                                                     00004290
                   MOVE WS-RATE TO VP-RATE                              00004300
               END-IF END-IF END-IF                                     00004310
             WHEN 029                                                   00004320
               MOVE 992 TO WS-MIN                                       00004330
               MOVE 41992 TO WS-MAX                                     00004340
               MOVE 0.1352 TO WS-RATE                                   00004350
               IF VP-STATE NOT = 'A'                                    00004360
                   MOVE 'VP0002' TO VP-RESULT                           00004370
               ELSE IF VP-CHANNEL NOT = 'D'                             00004380
                   MOVE 'VP0003' TO VP-RESULT                           00004390
               ELSE IF VP-AMOUNT < WS-MIN                               00004400
                    OR VP-AMOUNT > WS-MAX                               00004410
                   MOVE 'VP0004' TO VP-RESULT                           00004420
               ELSE                                                     00004430
                   MOVE WS-RATE TO VP-RATE                              00004440
               END-IF END-IF END-IF                                     00004450
             WHEN 030                                                   00004460
               MOVE 999 TO WS-MIN                                       00004470
               MOVE 42036 TO WS-MAX                                     00004480
               MOVE 0.1363 TO WS-RATE                                   00004490
               IF VP-STATE NOT = 'A'                                    00004500
                   MOVE 'VP0002' TO VP-RESULT                           00004510
               ELSE IF VP-CHANNEL NOT = 'S'                             00004520
                   MOVE 'VP0003' TO VP-RESULT                           00004530
               ELSE IF VP-AMOUNT < WS-MIN                               00004540
                    OR VP-AMOUNT > WS-MAX                               00004550
                   MOVE 'VP0004' TO VP-RESULT                           00004560
               ELSE                                                     00004570
                   MOVE WS-RATE TO VP-RATE                              00004580
               END-IF END-IF END-IF                                     00004590
             WHEN 031                                                   00004600
               MOVE 6 TO WS-MIN                                         00004610
               MOVE 41080 TO WS-MAX                                     00004620
               MOVE 0.1374 TO WS-RATE                                   00004630
               IF VP-STATE NOT = 'A'                                    00004640
                   MOVE 'VP0002' TO VP-RESULT                           00004650
               ELSE IF VP-CHANNEL NOT = 'T'                             00004660
                   MOVE 'VP0003' TO VP-RESULT                           00004670
               ELSE IF VP-AMOUNT < WS-MIN                               00004680
                    OR VP-AMOUNT > WS-MAX                               00004690
                   MOVE 'VP0004' TO VP-RESULT                           00004700
               ELSE                                                     00004710
                   MOVE WS-RATE TO VP-RATE                              00004720
               END-IF END-IF END-IF                                     00004730
             WHEN 032                                                   00004740
               MOVE 13 TO WS-MIN                                        00004750
               MOVE 41124 TO WS-MAX                                     00004760
               MOVE 0.1385 TO WS-RATE                                   00004770
               IF VP-STATE NOT = 'A'                                    00004780
                   MOVE 'VP0002' TO VP-RESULT                           00004790
               ELSE IF VP-CHANNEL NOT = 'D'                             00004800
                   MOVE 'VP0003' TO VP-RESULT                           00004810
               ELSE IF VP-AMOUNT < WS-MIN                               00004820
                    OR VP-AMOUNT > WS-MAX                               00004830
                   MOVE 'VP0004' TO VP-RESULT                           00004840
               ELSE                                                     00004850
                   MOVE WS-RATE TO VP-RATE                              00004860
               END-IF END-IF END-IF                                     00004870
             WHEN 033                                                   00004880
               MOVE 20 TO WS-MIN                                        00004890
               MOVE 41168 TO WS-MAX                                     00004900
               MOVE 0.1396 TO WS-RATE                                   00004910
               IF VP-STATE NOT = 'A'                                    00004920
                   MOVE 'VP0002' TO VP-RESULT                           00004930
               ELSE IF VP-CHANNEL NOT = 'S'                             00004940
                   MOVE 'VP0003' TO VP-RESULT                           00004950
               ELSE IF VP-AMOUNT < WS-MIN                               00004960
                    OR VP-AMOUNT > WS-MAX                               00004970
                   MOVE 'VP0004' TO VP-RESULT                           00004980
               ELSE                                                     00004990
                   MOVE WS-RATE TO VP-RATE                              00005000
               END-IF END-IF END-IF                                     00005010
             WHEN 034                                                   00005020
               MOVE 27 TO WS-MIN                                        00005030
               MOVE 41212 TO WS-MAX                                     00005040
               MOVE 0.1407 TO WS-RATE                                   00005050
               IF VP-STATE NOT = 'A'                                    00005060
                   MOVE 'VP0002' TO VP-RESULT                           00005070
               ELSE IF VP-CHANNEL NOT = 'T'                             00005080
                   MOVE 'VP0003' TO VP-RESULT                           00005090
               ELSE IF VP-AMOUNT < WS-MIN                               00005100
                    OR VP-AMOUNT > WS-MAX                               00005110
                   MOVE 'VP0004' TO VP-RESULT                           00005120
               ELSE                                                     00005130
                   MOVE WS-RATE TO VP-RATE                              00005140
               END-IF END-IF END-IF                                     00005150
             WHEN 035                                                   00005160
               MOVE 34 TO WS-MIN                                        00005170
               MOVE 41256 TO WS-MAX                                     00005180
               MOVE 0.1418 TO WS-RATE                                   00005190
               IF VP-STATE NOT = 'A'                                    00005200
                   MOVE 'VP0002' TO VP-RESULT                           00005210
               ELSE IF VP-CHANNEL NOT = 'D'                             00005220
                   MOVE 'VP0003' TO VP-RESULT                           00005230
               ELSE IF VP-AMOUNT < WS-MIN                               00005240
                    OR VP-AMOUNT > WS-MAX                               00005250
                   MOVE 'VP0004' TO VP-RESULT                           00005260
               ELSE                                                     00005270
                   MOVE WS-RATE TO VP-RATE                              00005280
               END-IF END-IF END-IF                                     00005290
             WHEN 036                                                   00005300
               MOVE 41 TO WS-MIN                                        00005310
               MOVE 41300 TO WS-MAX                                     00005320
               MOVE 0.1429 TO WS-RATE                                   00005330
               IF VP-STATE NOT = 'A'                                    00005340
                   MOVE 'VP0002' TO VP-RESULT                           00005350
               ELSE IF VP-CHANNEL NOT = 'S'                             00005360
                   MOVE 'VP0003' TO VP-RESULT                           00005370
               ELSE IF VP-AMOUNT < WS-MIN                               00005380
                    OR VP-AMOUNT > WS-MAX                               00005390
                   MOVE 'VP0004' TO VP-RESULT                           00005400
               ELSE                                                     00005410
                   MOVE WS-RATE TO VP-RATE                              00005420
               END-IF END-IF END-IF                                     00005430
             WHEN 037                                                   00005440
               MOVE 48 TO WS-MIN                                        00005450
               MOVE 41344 TO WS-MAX                                     00005460
               MOVE 0.1440 TO WS-RATE                                   00005470
               IF VP-STATE NOT = 'A'                                    00005480
                   MOVE 'VP0002' TO VP-RESULT                           00005490
               ELSE IF VP-CHANNEL NOT = 'T'                             00005500
                   MOVE 'VP0003' TO VP-RESULT                           00005510
               ELSE IF VP-AMOUNT < WS-MIN                               00005520
                    OR VP-AMOUNT > WS-MAX                               00005530
                   MOVE 'VP0004' TO VP-RESULT                           00005540
               ELSE                                                     00005550
                   MOVE WS-RATE TO VP-RATE                              00005560
               END-IF END-IF END-IF                                     00005570
             WHEN 038                                                   00005580
               MOVE 55 TO WS-MIN                                        00005590
               MOVE 41388 TO WS-MAX                                     00005600
               MOVE 0.1451 TO WS-RATE                                   00005610
               IF VP-STATE NOT = 'A'                                    00005620
                   MOVE 'VP0002' TO VP-RESULT                           00005630
               ELSE IF VP-CHANNEL NOT = 'D'                             00005640
                   MOVE 'VP0003' TO VP-RESULT                           00005650
               ELSE IF VP-AMOUNT < WS-MIN                               00005660
                    OR VP-AMOUNT > WS-MAX                               00005670
                   MOVE 'VP0004' TO VP-RESULT                           00005680
               ELSE                                                     00005690
                   MOVE WS-RATE TO VP-RATE                              00005700
               END-IF END-IF END-IF                                     00005710
             WHEN 039                                                   00005720
               MOVE 62 TO WS-MIN                                        00005730
               MOVE 41432 TO WS-MAX                                     00005740
               MOVE 0.1462 TO WS-RATE                                   00005750
               IF VP-STATE NOT = 'A'                                    00005760
                   MOVE 'VP0002' TO VP-RESULT                           00005770
               ELSE IF VP-CHANNEL NOT = 'S'                             00005780
                   MOVE 'VP0003' TO VP-RESULT                           00005790
               ELSE IF VP-AMOUNT < WS-MIN                               00005800
                    OR VP-AMOUNT > WS-MAX                               00005810
                   MOVE 'VP0004' TO VP-RESULT                           00005820
               ELSE                                                     00005830
                   MOVE WS-RATE TO VP-RATE                              00005840
               END-IF END-IF END-IF                                     00005850
             WHEN 040                                                   00005860
               MOVE 69 TO WS-MIN                                        00005870
               MOVE 41476 TO WS-MAX                                     00005880
               MOVE 0.1473 TO WS-RATE                                   00005890
               IF VP-STATE NOT = 'A'                                    00005900
                   MOVE 'VP0002' TO VP-RESULT                           00005910
               ELSE IF VP-CHANNEL NOT = 'T'                             00005920
                   MOVE 'VP0003' TO VP-RESULT                           00005930
               ELSE IF VP-AMOUNT < WS-MIN                               00005940
                    OR VP-AMOUNT > WS-MAX                               00005950
                   MOVE 'VP0004' TO VP-RESULT                           00005960
               ELSE                                                     00005970
                   MOVE WS-RATE TO VP-RATE                              00005980
               END-IF END-IF END-IF                                     00005990
             WHEN 041                                                   00006000
               MOVE 76 TO WS-MIN                                        00006010
               MOVE 41520 TO WS-MAX                                     00006020
               MOVE 0.1484 TO WS-RATE                                   00006030
               IF VP-STATE NOT = 'A'                                    00006040
                   MOVE 'VP0002' TO VP-RESULT                           00006050
               ELSE IF VP-CHANNEL NOT = 'D'                             00006060
                   MOVE 'VP0003' TO VP-RESULT                           00006070
               ELSE IF VP-AMOUNT < WS-MIN                               00006080
                    OR VP-AMOUNT > WS-MAX                               00006090
                   MOVE 'VP0004' TO VP-RESULT                           00006100
               ELSE                                                     00006110
                   MOVE WS-RATE TO VP-RATE                              00006120
               END-IF END-IF END-IF                                     00006130
             WHEN 042                                                   00006140
               MOVE 83 TO WS-MIN                                        00006150
               MOVE 41564 TO WS-MAX                                     00006160
               MOVE 0.1495 TO WS-RATE                                   00006170
               IF VP-STATE NOT = 'A'                                    00006180
                   MOVE 'VP0002' TO VP-RESULT                           00006190
               ELSE IF VP-CHANNEL NOT = 'S'                             00006200
                   MOVE 'VP0003' TO VP-RESULT                           00006210
               ELSE IF VP-AMOUNT < WS-MIN                               00006220
                    OR VP-AMOUNT > WS-MAX                               00006230
                   MOVE 'VP0004' TO VP-RESULT                           00006240
               ELSE                                                     00006250
                   MOVE WS-RATE TO VP-RATE                              00006260
               END-IF END-IF END-IF                                     00006270
             WHEN 043                                                   00006280
               MOVE 90 TO WS-MIN                                        00006290
               MOVE 41608 TO WS-MAX                                     00006300
               MOVE 0.1506 TO WS-RATE                                   00006310
               IF VP-STATE NOT = 'A'                                    00006320
                   MOVE 'VP0002' TO VP-RESULT                           00006330
               ELSE IF VP-CHANNEL NOT = 'T'                             00006340
                   MOVE 'VP0003' TO VP-RESULT                           00006350
               ELSE IF VP-AMOUNT < WS-MIN                               00006360
                    OR VP-AMOUNT > WS-MAX                               00006370
                   MOVE 'VP0004' TO VP-RESULT                           00006380
               ELSE                                                     00006390
                   MOVE WS-RATE TO VP-RATE                              00006400
               END-IF END-IF END-IF                                     00006410
             WHEN 044                                                   00006420
               MOVE 97 TO WS-MIN                                        00006430
               MOVE 41652 TO WS-MAX                                     00006440
               MOVE 0.1517 TO WS-RATE                                   00006450
               IF VP-STATE NOT = 'A'                                    00006460
                   MOVE 'VP0002' TO VP-RESULT                           00006470
               ELSE IF VP-CHANNEL NOT = 'D'                             00006480
                   MOVE 'VP0003' TO VP-RESULT                           00006490
               ELSE IF VP-AMOUNT < WS-MIN                               00006500
                    OR VP-AMOUNT > WS-MAX                               00006510
                   MOVE 'VP0004' TO VP-RESULT                           00006520
               ELSE                                                     00006530
                   MOVE WS-RATE TO VP-RATE                              00006540
               END-IF END-IF END-IF                                     00006550
             WHEN 045                                                   00006560
               MOVE 104 TO WS-MIN                                       00006570
               MOVE 41696 TO WS-MAX                                     00006580
               MOVE 0.1528 TO WS-RATE                                   00006590
               IF VP-STATE NOT = 'A'                                    00006600
                   MOVE 'VP0002' TO VP-RESULT                           00006610
               ELSE IF VP-CHANNEL NOT = 'S'                             00006620
                   MOVE 'VP0003' TO VP-RESULT                           00006630
               ELSE IF VP-AMOUNT < WS-MIN                               00006640
                    OR VP-AMOUNT > WS-MAX                               00006650
                   MOVE 'VP0004' TO VP-RESULT                           00006660
               ELSE                                                     00006670
                   MOVE WS-RATE TO VP-RATE                              00006680
               END-IF END-IF END-IF                                     00006690
             WHEN 046                                                   00006700
               MOVE 111 TO WS-MIN                                       00006710
               MOVE 41740 TO WS-MAX                                     00006720
               MOVE 0.1539 TO WS-RATE                                   00006730
               IF VP-STATE NOT = 'A'                                    00006740
                   MOVE 'VP0002' TO VP-RESULT                           00006750
               ELSE IF VP-CHANNEL NOT = 'T'                             00006760
                   MOVE 'VP0003' TO VP-RESULT                           00006770
               ELSE IF VP-AMOUNT < WS-MIN                               00006780
                    OR VP-AMOUNT > WS-MAX                               00006790
                   MOVE 'VP0004' TO VP-RESULT                           00006800
               ELSE                                                     00006810
                   MOVE WS-RATE TO VP-RATE                              00006820
               END-IF END-IF END-IF                                     00006830
             WHEN 047                                                   00006840
               MOVE 118 TO WS-MIN                                       00006850
               MOVE 41784 TO WS-MAX                                     00006860
               MOVE 0.1550 TO WS-RATE                                   00006870
               IF VP-STATE NOT = 'A'                                    00006880
                   MOVE 'VP0002' TO VP-RESULT                           00006890
               ELSE IF VP-CHANNEL NOT = 'D'                             00006900
                   MOVE 'VP0003' TO VP-RESULT                           00006910
               ELSE IF VP-AMOUNT < WS-MIN                               00006920
                    OR VP-AMOUNT > WS-MAX                               00006930
                   MOVE 'VP0004' TO VP-RESULT                           00006940
               ELSE                                                     00006950
                   MOVE WS-RATE TO VP-RATE                              00006960
               END-IF END-IF END-IF                                     00006970
             WHEN 048                                                   00006980
               MOVE 125 TO WS-MIN                                       00006990
               MOVE 41828 TO WS-MAX                                     00007000
               MOVE 0.1561 TO WS-RATE                                   00007010
               IF VP-STATE NOT = 'A'                                    00007020
                   MOVE 'VP0002' TO VP-RESULT                           00007030
               ELSE IF VP-CHANNEL NOT = 'S'                             00007040
                   MOVE 'VP0003' TO VP-RESULT                           00007050
               ELSE IF VP-AMOUNT < WS-MIN                               00007060
                    OR VP-AMOUNT > WS-MAX                               00007070
                   MOVE 'VP0004' TO VP-RESULT                           00007080
               ELSE                                                     00007090
                   MOVE WS-RATE TO VP-RATE                              00007100
               END-IF END-IF END-IF                                     00007110
             WHEN 049                                                   00007120
               MOVE 132 TO WS-MIN                                       00007130
               MOVE 41872 TO WS-MAX                                     00007140
               MOVE 0.1572 TO WS-RATE                                   00007150
               IF VP-STATE NOT = 'A'                                    00007160
                   MOVE 'VP0002' TO VP-RESULT                           00007170
               ELSE IF VP-CHANNEL NOT = 'T'                             00007180
                   MOVE 'VP0003' TO VP-RESULT                           00007190
               ELSE IF VP-AMOUNT < WS-MIN                               00007200
                    OR VP-AMOUNT > WS-MAX                               00007210
                   MOVE 'VP0004' TO VP-RESULT                           00007220
               ELSE                                                     00007230
                   MOVE WS-RATE TO VP-RATE                              00007240
               END-IF END-IF END-IF                                     00007250
             WHEN 050                                                   00007260
               MOVE 139 TO WS-MIN                                       00007270
               MOVE 41916 TO WS-MAX                                     00007280
               MOVE 0.1583 TO WS-RATE                                   00007290
               IF VP-STATE NOT = 'A'                                    00007300
                   MOVE 'VP0002' TO VP-RESULT                           00007310
               ELSE IF VP-CHANNEL NOT = 'D'                             00007320
                   MOVE 'VP0003' TO VP-RESULT                           00007330
               ELSE IF VP-AMOUNT < WS-MIN                               00007340
                    OR VP-AMOUNT > WS-MAX                               00007350
                   MOVE 'VP0004' TO VP-RESULT                           00007360
               ELSE                                                     00007370
                   MOVE WS-RATE TO VP-RATE                              00007380
               END-IF END-IF END-IF                                     00007390
             WHEN 051                                                   00007400
               MOVE 146 TO WS-MIN                                       00007410
               MOVE 41960 TO WS-MAX                                     00007420
               MOVE 0.1594 TO WS-RATE                                   00007430
               IF VP-STATE NOT = 'A'                                    00007440
                   MOVE 'VP0002' TO VP-RESULT                           00007450
               ELSE IF VP-CHANNEL NOT = 'S'                             00007460
                   MOVE 'VP0003' TO VP-RESULT                           00007470
               ELSE IF VP-AMOUNT < WS-MIN                               00007480
                    OR VP-AMOUNT > WS-MAX                               00007490
                   MOVE 'VP0004' TO VP-RESULT                           00007500
               ELSE                                                     00007510
                   MOVE WS-RATE TO VP-RATE                              00007520
               END-IF END-IF END-IF                                     00007530
             WHEN 052                                                   00007540
               MOVE 153 TO WS-MIN                                       00007550
               MOVE 42004 TO WS-MAX                                     00007560
               MOVE 0.1605 TO WS-RATE                                   00007570
               IF VP-STATE NOT = 'A'                                    00007580
                   MOVE 'VP0002' TO VP-RESULT                           00007590
               ELSE IF VP-CHANNEL NOT = 'T'                             00007600
                   MOVE 'VP0003' TO VP-RESULT                           00007610
               ELSE IF VP-AMOUNT < WS-MIN                               00007620
                    OR VP-AMOUNT > WS-MAX                               00007630
                   MOVE 'VP0004' TO VP-RESULT                           00007640
               ELSE                                                     00007650
                   MOVE WS-RATE TO VP-RATE                              00007660
               END-IF END-IF END-IF                                     00007670
             WHEN 053                                                   00007680
               MOVE 160 TO WS-MIN                                       00007690
               MOVE 42048 TO WS-MAX                                     00007700
               MOVE 0.1616 TO WS-RATE                                   00007710
               IF VP-STATE NOT = 'A'                                    00007720
                   MOVE 'VP0002' TO VP-RESULT                           00007730
               ELSE IF VP-CHANNEL NOT = 'D'                             00007740
                   MOVE 'VP0003' TO VP-RESULT                           00007750
               ELSE IF VP-AMOUNT < WS-MIN                               00007760
                    OR VP-AMOUNT > WS-MAX                               00007770
                   MOVE 'VP0004' TO VP-RESULT                           00007780
               ELSE                                                     00007790
                   MOVE WS-RATE TO VP-RATE                              00007800
               END-IF END-IF END-IF                                     00007810
             WHEN 054                                                   00007820
               MOVE 167 TO WS-MIN                                       00007830
               MOVE 42092 TO WS-MAX                                     00007840
               MOVE 0.1627 TO WS-RATE                                   00007850
               IF VP-STATE NOT = 'A'                                    00007860
                   MOVE 'VP0002' TO VP-RESULT                           00007870
               ELSE IF VP-CHANNEL NOT = 'S'                             00007880
                   MOVE 'VP0003' TO VP-RESULT                           00007890
               ELSE IF VP-AMOUNT < WS-MIN                               00007900
                    OR VP-AMOUNT > WS-MAX                               00007910
                   MOVE 'VP0004' TO VP-RESULT                           00007920
               ELSE                                                     00007930
                   MOVE WS-RATE TO VP-RATE                              00007940
               END-IF END-IF END-IF                                     00007950
             WHEN 055                                                   00007960
               MOVE 174 TO WS-MIN                                       00007970
               MOVE 42136 TO WS-MAX                                     00007980
               MOVE 0.1638 TO WS-RATE                                   00007990
               IF VP-STATE NOT = 'A'                                    00008000
                   MOVE 'VP0002' TO VP-RESULT                           00008010
               ELSE IF VP-CHANNEL NOT = 'T'                             00008020
                   MOVE 'VP0003' TO VP-RESULT                           00008030
               ELSE IF VP-AMOUNT < WS-MIN                               00008040
                    OR VP-AMOUNT > WS-MAX                               00008050
                   MOVE 'VP0004' TO VP-RESULT                           00008060
               ELSE                                                     00008070
                   MOVE WS-RATE TO VP-RATE                              00008080
               END-IF END-IF END-IF                                     00008090
             WHEN 056                                                   00008100
               MOVE 181 TO WS-MIN                                       00008110
               MOVE 42180 TO WS-MAX                                     00008120
               MOVE 0.1649 TO WS-RATE                                   00008130
               IF VP-STATE NOT = 'A'                                    00008140
                   MOVE 'VP0002' TO VP-RESULT                           00008150
               ELSE IF VP-CHANNEL NOT = 'D'                             00008160
                   MOVE 'VP0003' TO VP-RESULT                           00008170
               ELSE IF VP-AMOUNT < WS-MIN                               00008180
                    OR VP-AMOUNT > WS-MAX                               00008190
                   MOVE 'VP0004' TO VP-RESULT                           00008200
               ELSE                                                     00008210
                   MOVE WS-RATE TO VP-RATE                              00008220
               END-IF END-IF END-IF                                     00008230
             WHEN 057                                                   00008240
               MOVE 188 TO WS-MIN                                       00008250
               MOVE 42224 TO WS-MAX                                     00008260
               MOVE 0.1660 TO WS-RATE                                   00008270
               IF VP-STATE NOT = 'A'                                    00008280
                   MOVE 'VP0002' TO VP-RESULT                           00008290
               ELSE IF VP-CHANNEL NOT = 'S'                             00008300
                   MOVE 'VP0003' TO VP-RESULT                           00008310
               ELSE IF VP-AMOUNT < WS-MIN                               00008320
                    OR VP-AMOUNT > WS-MAX                               00008330
                   MOVE 'VP0004' TO VP-RESULT                           00008340
               ELSE                                                     00008350
                   MOVE WS-RATE TO VP-RATE                              00008360
               END-IF END-IF END-IF                                     00008370
             WHEN 058                                                   00008380
               MOVE 195 TO WS-MIN                                       00008390
               MOVE 42268 TO WS-MAX                                     00008400
               MOVE 0.1671 TO WS-RATE                                   00008410
               IF VP-STATE NOT = 'A'                                    00008420
                   MOVE 'VP0002' TO VP-RESULT                           00008430
               ELSE IF VP-CHANNEL NOT = 'T'                             00008440
                   MOVE 'VP0003' TO VP-RESULT                           00008450
               ELSE IF VP-AMOUNT < WS-MIN                               00008460
                    OR VP-AMOUNT > WS-MAX                               00008470
                   MOVE 'VP0004' TO VP-RESULT                           00008480
               ELSE                                                     00008490
                   MOVE WS-RATE TO VP-RATE                              00008500
               END-IF END-IF END-IF                                     00008510
             WHEN 059                                                   00008520
               MOVE 202 TO WS-MIN                                       00008530
               MOVE 42312 TO WS-MAX                                     00008540
               MOVE 0.1682 TO WS-RATE                                   00008550
               IF VP-STATE NOT = 'A'                                    00008560
                   MOVE 'VP0002' TO VP-RESULT                           00008570
               ELSE IF VP-CHANNEL NOT = 'D'                             00008580
                   MOVE 'VP0003' TO VP-RESULT                           00008590
               ELSE IF VP-AMOUNT < WS-MIN                               00008600
                    OR VP-AMOUNT > WS-MAX                               00008610
                   MOVE 'VP0004' TO VP-RESULT                           00008620
               ELSE                                                     00008630
                   MOVE WS-RATE TO VP-RATE                              00008640
               END-IF END-IF END-IF                                     00008650
             WHEN 060                                                   00008660
               MOVE 209 TO WS-MIN                                       00008670
               MOVE 42356 TO WS-MAX                                     00008680
               MOVE 0.1693 TO WS-RATE                                   00008690
               IF VP-STATE NOT = 'A'                                    00008700
                   MOVE 'VP0002' TO VP-RESULT                           00008710
               ELSE IF VP-CHANNEL NOT = 'S'                             00008720
                   MOVE 'VP0003' TO VP-RESULT                           00008730
               ELSE IF VP-AMOUNT < WS-MIN                               00008740
                    OR VP-AMOUNT > WS-MAX                               00008750
                   MOVE 'VP0004' TO VP-RESULT                           00008760
               ELSE                                                     00008770
                   MOVE WS-RATE TO VP-RATE                              00008780
               END-IF END-IF END-IF                                     00008790
             WHEN 061                                                   00008800
               MOVE 216 TO WS-MIN                                       00008810
               MOVE 42400 TO WS-MAX                                     00008820
               MOVE 0.1704 TO WS-RATE                                   00008830
               IF VP-STATE NOT = 'A'                                    00008840
                   MOVE 'VP0002' TO VP-RESULT                           00008850
               ELSE IF VP-CHANNEL NOT = 'T'                             00008860
                   MOVE 'VP0003' TO VP-RESULT                           00008870
               ELSE IF VP-AMOUNT < WS-MIN                               00008880
                    OR VP-AMOUNT > WS-MAX                               00008890
                   MOVE 'VP0004' TO VP-RESULT                           00008900
               ELSE                                                     00008910
                   MOVE WS-RATE TO VP-RATE                              00008920
               END-IF END-IF END-IF                                     00008930
             WHEN 062                                                   00008940
               MOVE 223 TO WS-MIN                                       00008950
               MOVE 42444 TO WS-MAX                                     00008960
               MOVE 0.1715 TO WS-RATE                                   00008970
               IF VP-STATE NOT = 'A'                                    00008980
                   MOVE 'VP0002' TO VP-RESULT                           00008990
               ELSE IF VP-CHANNEL NOT = 'D'                             00009000
                   MOVE 'VP0003' TO VP-RESULT                           00009010
               ELSE IF VP-AMOUNT < WS-MIN                               00009020
                    OR VP-AMOUNT > WS-MAX                               00009030
                   MOVE 'VP0004' TO VP-RESULT                           00009040
               ELSE                                                     00009050
                   MOVE WS-RATE TO VP-RATE                              00009060
               END-IF END-IF END-IF                                     00009070
             WHEN 063                                                   00009080
               MOVE 230 TO WS-MIN                                       00009090
               MOVE 42488 TO WS-MAX                                     00009100
               MOVE 0.1726 TO WS-RATE                                   00009110
               IF VP-STATE NOT = 'A'                                    00009120
                   MOVE 'VP0002' TO VP-RESULT                           00009130
               ELSE IF VP-CHANNEL NOT = 'S'                             00009140
                   MOVE 'VP0003' TO VP-RESULT                           00009150
               ELSE IF VP-AMOUNT < WS-MIN                               00009160
                    OR VP-AMOUNT > WS-MAX                               00009170
                   MOVE 'VP0004' TO VP-RESULT                           00009180
               ELSE                                                     00009190
                   MOVE WS-RATE TO VP-RATE                              00009200
               END-IF END-IF END-IF                                     00009210
             WHEN 064                                                   00009220
               MOVE 237 TO WS-MIN                                       00009230
               MOVE 42532 TO WS-MAX                                     00009240
               MOVE 0.1737 TO WS-RATE                                   00009250
               IF VP-STATE NOT = 'A'                                    00009260
                   MOVE 'VP0002' TO VP-RESULT                           00009270
               ELSE IF VP-CHANNEL NOT = 'T'                             00009280
                   MOVE 'VP0003' TO VP-RESULT                           00009290
               ELSE IF VP-AMOUNT < WS-MIN                               00009300
                    OR VP-AMOUNT > WS-MAX                               00009310
                   MOVE 'VP0004' TO VP-RESULT                           00009320
               ELSE                                                     00009330
                   MOVE WS-RATE TO VP-RATE                              00009340
               END-IF END-IF END-IF                                     00009350
             WHEN 065                                                   00009360
               MOVE 244 TO WS-MIN                                       00009370
               MOVE 42576 TO WS-MAX                                     00009380
               MOVE 0.1748 TO WS-RATE                                   00009390
               IF VP-STATE NOT = 'A'                                    00009400
                   MOVE 'VP0002' TO VP-RESULT                           00009410
               ELSE IF VP-CHANNEL NOT = 'D'                             00009420
                   MOVE 'VP0003' TO VP-RESULT                           00009430
               ELSE IF VP-AMOUNT < WS-MIN                               00009440
                    OR VP-AMOUNT > WS-MAX                               00009450
                   MOVE 'VP0004' TO VP-RESULT                           00009460
               ELSE                                                     00009470
                   MOVE WS-RATE TO VP-RATE                              00009480
               END-IF END-IF END-IF                                     00009490
             WHEN 066                                                   00009500
               MOVE 251 TO WS-MIN                                       00009510
               MOVE 42620 TO WS-MAX                                     00009520
               MOVE 0.1759 TO WS-RATE                                   00009530
               IF VP-STATE NOT = 'A'                                    00009540
                   MOVE 'VP0002' TO VP-RESULT                           00009550
               ELSE IF VP-CHANNEL NOT = 'S'                             00009560
                   MOVE 'VP0003' TO VP-RESULT                           00009570
               ELSE IF VP-AMOUNT < WS-MIN                               00009580
                    OR VP-AMOUNT > WS-MAX                               00009590
                   MOVE 'VP0004' TO VP-RESULT                           00009600
               ELSE                                                     00009610
                   MOVE WS-RATE TO VP-RATE                              00009620
               END-IF END-IF END-IF                                     00009630
             WHEN 067                                                   00009640
               MOVE 258 TO WS-MIN                                       00009650
               MOVE 42664 TO WS-MAX                                     00009660
               MOVE 0.1770 TO WS-RATE                                   00009670
               IF VP-STATE NOT = 'A'                                    00009680
                   MOVE 'VP0002' TO VP-RESULT                           00009690
               ELSE IF VP-CHANNEL NOT = 'T'                             00009700
                   MOVE 'VP0003' TO VP-RESULT                           00009710
               ELSE IF VP-AMOUNT < WS-MIN                               00009720
                    OR VP-AMOUNT > WS-MAX                               00009730
                   MOVE 'VP0004' TO VP-RESULT                           00009740
               ELSE                                                     00009750
                   MOVE WS-RATE TO VP-RATE                              00009760
               END-IF END-IF END-IF                                     00009770
             WHEN 068                                                   00009780
               MOVE 265 TO WS-MIN                                       00009790
               MOVE 42708 TO WS-MAX                                     00009800
               MOVE 0.1781 TO WS-RATE                                   00009810
               IF VP-STATE NOT = 'A'                                    00009820
                   MOVE 'VP0002' TO VP-RESULT                           00009830
               ELSE IF VP-CHANNEL NOT = 'D'                             00009840
                   MOVE 'VP0003' TO VP-RESULT                           00009850
               ELSE IF VP-AMOUNT < WS-MIN                               00009860
                    OR VP-AMOUNT > WS-MAX                               00009870
                   MOVE 'VP0004' TO VP-RESULT                           00009880
               ELSE                                                     00009890
                   MOVE WS-RATE TO VP-RATE                              00009900
               END-IF END-IF END-IF                                     00009910
             WHEN 069                                                   00009920
               MOVE 272 TO WS-MIN                                       00009930
               MOVE 42752 TO WS-MAX                                     00009940
               MOVE 0.1792 TO WS-RATE                                   00009950
               IF VP-STATE NOT = 'A'                                    00009960
                   MOVE 'VP0002' TO VP-RESULT                           00009970
               ELSE IF VP-CHANNEL NOT = 'S'                             00009980
                   MOVE 'VP0003' TO VP-RESULT                           00009990
               ELSE IF VP-AMOUNT < WS-MIN                               00010000
                    OR VP-AMOUNT > WS-MAX                               00010010
                   MOVE 'VP0004' TO VP-RESULT                           00010020
               ELSE                                                     00010030
                   MOVE WS-RATE TO VP-RATE                              00010040
               END-IF END-IF END-IF                                     00010050
             WHEN 070                                                   00010060
               MOVE 279 TO WS-MIN                                       00010070
               MOVE 42796 TO WS-MAX                                     00010080
               MOVE 0.1803 TO WS-RATE                                   00010090
               IF VP-STATE NOT = 'A'                                    00010100
                   MOVE 'VP0002' TO VP-RESULT                           00010110
               ELSE IF VP-CHANNEL NOT = 'T'                             00010120
                   MOVE 'VP0003' TO VP-RESULT                           00010130
               ELSE IF VP-AMOUNT < WS-MIN                               00010140
                    OR VP-AMOUNT > WS-MAX                               00010150
                   MOVE 'VP0004' TO VP-RESULT                           00010160
               ELSE                                                     00010170
                   MOVE WS-RATE TO VP-RATE                              00010180
               END-IF END-IF END-IF                                     00010190
             WHEN 071                                                   00010200
               MOVE 286 TO WS-MIN                                       00010210
               MOVE 42840 TO WS-MAX                                     00010220
               MOVE 0.1814 TO WS-RATE                                   00010230
               IF VP-STATE NOT = 'A'                                    00010240
                   MOVE 'VP0002' TO VP-RESULT                           00010250
               ELSE IF VP-CHANNEL NOT = 'D'                             00010260
                   MOVE 'VP0003' TO VP-RESULT                           00010270
               ELSE IF VP-AMOUNT < WS-MIN                               00010280
                    OR VP-AMOUNT > WS-MAX                               00010290
                   MOVE 'VP0004' TO VP-RESULT                           00010300
               ELSE                                                     00010310
                   MOVE WS-RATE TO VP-RATE                              00010320
               END-IF END-IF END-IF                                     00010330
             WHEN 072                                                   00010340
               MOVE 293 TO WS-MIN                                       00010350
               MOVE 42884 TO WS-MAX                                     00010360
               MOVE 0.1825 TO WS-RATE                                   00010370
               IF VP-STATE NOT = 'A'                                    00010380
                   MOVE 'VP0002' TO VP-RESULT                           00010390
               ELSE IF VP-CHANNEL NOT = 'S'                             00010400
                   MOVE 'VP0003' TO VP-RESULT                           00010410
               ELSE IF VP-AMOUNT < WS-MIN                               00010420
                    OR VP-AMOUNT > WS-MAX                               00010430
                   MOVE 'VP0004' TO VP-RESULT                           00010440
               ELSE                                                     00010450
                   MOVE WS-RATE TO VP-RATE                              00010460
               END-IF END-IF END-IF                                     00010470
             WHEN 073                                                   00010480
               MOVE 300 TO WS-MIN                                       00010490
               MOVE 42928 TO WS-MAX                                     00010500
               MOVE 0.1836 TO WS-RATE                                   00010510
               IF VP-STATE NOT = 'A'                                    00010520
                   MOVE 'VP0002' TO VP-RESULT                           00010530
               ELSE IF VP-CHANNEL NOT = 'T'                             00010540
                   MOVE 'VP0003' TO VP-RESULT                           00010550
               ELSE IF VP-AMOUNT < WS-MIN                               00010560
                    OR VP-AMOUNT > WS-MAX                               00010570
                   MOVE 'VP0004' TO VP-RESULT                           00010580
               ELSE                                                     00010590
                   MOVE WS-RATE TO VP-RATE                              00010600
               END-IF END-IF END-IF                                     00010610
             WHEN 074                                                   00010620
               MOVE 307 TO WS-MIN                                       00010630
               MOVE 42972 TO WS-MAX                                     00010640
               MOVE 0.1847 TO WS-RATE                                   00010650
               IF VP-STATE NOT = 'A'                                    00010660
                   MOVE 'VP0002' TO VP-RESULT                           00010670
               ELSE IF VP-CHANNEL NOT = 'D'                             00010680
                   MOVE 'VP0003' TO VP-RESULT                           00010690
               ELSE IF VP-AMOUNT < WS-MIN                               00010700
                    OR VP-AMOUNT > WS-MAX                               00010710
                   MOVE 'VP0004' TO VP-RESULT                           00010720
               ELSE                                                     00010730
                   MOVE WS-RATE TO VP-RATE                              00010740
               END-IF END-IF END-IF                                     00010750
             WHEN 075                                                   00010760
               MOVE 314 TO WS-MIN                                       00010770
               MOVE 43016 TO WS-MAX                                     00010780
               MOVE 0.1858 TO WS-RATE                                   00010790
               IF VP-STATE NOT = 'A'                                    00010800
                   MOVE 'VP0002' TO VP-RESULT                           00010810
               ELSE IF VP-CHANNEL NOT = 'S'                             00010820
                   MOVE 'VP0003' TO VP-RESULT                           00010830
               ELSE IF VP-AMOUNT < WS-MIN                               00010840
                    OR VP-AMOUNT > WS-MAX                               00010850
                   MOVE 'VP0004' TO VP-RESULT                           00010860
               ELSE                                                     00010870
                   MOVE WS-RATE TO VP-RATE                              00010880
               END-IF END-IF END-IF                                     00010890
             WHEN 076                                                   00010900
               MOVE 321 TO WS-MIN                                       00010910
               MOVE 43060 TO WS-MAX                                     00010920
               MOVE 0.1869 TO WS-RATE                                   00010930
               IF VP-STATE NOT = 'A'                                    00010940
                   MOVE 'VP0002' TO VP-RESULT                           00010950
               ELSE IF VP-CHANNEL NOT = 'T'                             00010960
                   MOVE 'VP0003' TO VP-RESULT                           00010970
               ELSE IF VP-AMOUNT < WS-MIN                               00010980
                    OR VP-AMOUNT > WS-MAX                               00010990
                   MOVE 'VP0004' TO VP-RESULT                           00011000
               ELSE                                                     00011010
                   MOVE WS-RATE TO VP-RATE                              00011020
               END-IF END-IF END-IF                                     00011030
             WHEN 077                                                   00011040
               MOVE 328 TO WS-MIN                                       00011050
               MOVE 43104 TO WS-MAX                                     00011060
               MOVE 0.1880 TO WS-RATE                                   00011070
               IF VP-STATE NOT = 'A'                                    00011080
                   MOVE 'VP0002' TO VP-RESULT                           00011090
               ELSE IF VP-CHANNEL NOT = 'D'                             00011100
                   MOVE 'VP0003' TO VP-RESULT                           00011110
               ELSE IF VP-AMOUNT < WS-MIN                               00011120
                    OR VP-AMOUNT > WS-MAX                               00011130
                   MOVE 'VP0004' TO VP-RESULT                           00011140
               ELSE                                                     00011150
                   MOVE WS-RATE TO VP-RATE                              00011160
               END-IF END-IF END-IF                                     00011170
             WHEN 078                                                   00011180
               MOVE 335 TO WS-MIN                                       00011190
               MOVE 43148 TO WS-MAX                                     00011200
               MOVE 0.1891 TO WS-RATE                                   00011210
               IF VP-STATE NOT = 'A'                                    00011220
                   MOVE 'VP0002' TO VP-RESULT                           00011230
               ELSE IF VP-CHANNEL NOT = 'S'                             00011240
                   MOVE 'VP0003' TO VP-RESULT                           00011250
               ELSE IF VP-AMOUNT < WS-MIN                               00011260
                    OR VP-AMOUNT > WS-MAX                               00011270
                   MOVE 'VP0004' TO VP-RESULT                           00011280
               ELSE                                                     00011290
                   MOVE WS-RATE TO VP-RATE                              00011300
               END-IF END-IF END-IF                                     00011310
             WHEN 079                                                   00011320
               MOVE 342 TO WS-MIN                                       00011330
               MOVE 43192 TO WS-MAX                                     00011340
               MOVE 0.1902 TO WS-RATE                                   00011350
               IF VP-STATE NOT = 'A'                                    00011360
                   MOVE 'VP0002' TO VP-RESULT                           00011370
               ELSE IF VP-CHANNEL NOT = 'T'                             00011380
                   MOVE 'VP0003' TO VP-RESULT                           00011390
               ELSE IF VP-AMOUNT < WS-MIN                               00011400
                    OR VP-AMOUNT > WS-MAX                               00011410
                   MOVE 'VP0004' TO VP-RESULT                           00011420
               ELSE                                                     00011430
                   MOVE WS-RATE TO VP-RATE                              00011440
               END-IF END-IF END-IF                                     00011450
             WHEN 080                                                   00011460
               MOVE 349 TO WS-MIN                                       00011470
               MOVE 43236 TO WS-MAX                                     00011480
               MOVE 0.1913 TO WS-RATE                                   00011490
               IF VP-STATE NOT = 'A'                                    00011500
                   MOVE 'VP0002' TO VP-RESULT                           00011510
               ELSE IF VP-CHANNEL NOT = 'D'                             00011520
                   MOVE 'VP0003' TO VP-RESULT                           00011530
               ELSE IF VP-AMOUNT < WS-MIN                               00011540
                    OR VP-AMOUNT > WS-MAX                               00011550
                   MOVE 'VP0004' TO VP-RESULT                           00011560
               ELSE                                                     00011570
                   MOVE WS-RATE TO VP-RATE                              00011580
               END-IF END-IF END-IF                                     00011590
             WHEN 081                                                   00011600
               MOVE 356 TO WS-MIN                                       00011610
               MOVE 43280 TO WS-MAX                                     00011620
               MOVE 0.1924 TO WS-RATE                                   00011630
               IF VP-STATE NOT = 'A'                                    00011640
                   MOVE 'VP0002' TO VP-RESULT                           00011650
               ELSE IF VP-CHANNEL NOT = 'S'                             00011660
                   MOVE 'VP0003' TO VP-RESULT                           00011670
               ELSE IF VP-AMOUNT < WS-MIN                               00011680
                    OR VP-AMOUNT > WS-MAX                               00011690
                   MOVE 'VP0004' TO VP-RESULT                           00011700
               ELSE                                                     00011710
                   MOVE WS-RATE TO VP-RATE                              00011720
               END-IF END-IF END-IF                                     00011730
             WHEN 082                                                   00011740
               MOVE 363 TO WS-MIN                                       00011750
               MOVE 43324 TO WS-MAX                                     00011760
               MOVE 0.1935 TO WS-RATE                                   00011770
               IF VP-STATE NOT = 'A'                                    00011780
                   MOVE 'VP0002' TO VP-RESULT                           00011790
               ELSE IF VP-CHANNEL NOT = 'T'                             00011800
                   MOVE 'VP0003' TO VP-RESULT                           00011810
               ELSE IF VP-AMOUNT < WS-MIN                               00011820
                    OR VP-AMOUNT > WS-MAX                               00011830
                   MOVE 'VP0004' TO VP-RESULT                           00011840
               ELSE                                                     00011850
                   MOVE WS-RATE TO VP-RATE                              00011860
               END-IF END-IF END-IF                                     00011870
             WHEN 083                                                   00011880
               MOVE 370 TO WS-MIN                                       00011890
               MOVE 43368 TO WS-MAX                                     00011900
               MOVE 0.1946 TO WS-RATE                                   00011910
               IF VP-STATE NOT = 'A'                                    00011920
                   MOVE 'VP0002' TO VP-RESULT                           00011930
               ELSE IF VP-CHANNEL NOT = 'D'                             00011940
                   MOVE 'VP0003' TO VP-RESULT                           00011950
               ELSE IF VP-AMOUNT < WS-MIN                               00011960
                    OR VP-AMOUNT > WS-MAX                               00011970
                   MOVE 'VP0004' TO VP-RESULT                           00011980
               ELSE                                                     00011990
                   MOVE WS-RATE TO VP-RATE                              00012000
               END-IF END-IF END-IF                                     00012010
             WHEN 084                                                   00012020
               MOVE 377 TO WS-MIN                                       00012030
               MOVE 43412 TO WS-MAX                                     00012040
               MOVE 0.1957 TO WS-RATE                                   00012050
               IF VP-STATE NOT = 'A'                                    00012060
                   MOVE 'VP0002' TO VP-RESULT                           00012070
               ELSE IF VP-CHANNEL NOT = 'S'                             00012080
                   MOVE 'VP0003' TO VP-RESULT                           00012090
               ELSE IF VP-AMOUNT < WS-MIN                               00012100
                    OR VP-AMOUNT > WS-MAX                               00012110
                   MOVE 'VP0004' TO VP-RESULT                           00012120
               ELSE                                                     00012130
                   MOVE WS-RATE TO VP-RATE                              00012140
               END-IF END-IF END-IF                                     00012150
             WHEN 085                                                   00012160
               MOVE 384 TO WS-MIN                                       00012170
               MOVE 43456 TO WS-MAX                                     00012180
               MOVE 0.1968 TO WS-RATE                                   00012190
               IF VP-STATE NOT = 'A'                                    00012200
                   MOVE 'VP0002' TO VP-RESULT                           00012210
               ELSE IF VP-CHANNEL NOT = 'T'                             00012220
                   MOVE 'VP0003' TO VP-RESULT                           00012230
               ELSE IF VP-AMOUNT < WS-MIN                               00012240
                    OR VP-AMOUNT > WS-MAX                               00012250
                   MOVE 'VP0004' TO VP-RESULT                           00012260
               ELSE                                                     00012270
                   MOVE WS-RATE TO VP-RATE                              00012280
               END-IF END-IF END-IF                                     00012290
             WHEN 086                                                   00012300
               MOVE 391 TO WS-MIN                                       00012310
               MOVE 43500 TO WS-MAX                                     00012320
               MOVE 0.1979 TO WS-RATE                                   00012330
               IF VP-STATE NOT = 'A'                                    00012340
                   MOVE 'VP0002' TO VP-RESULT                           00012350
               ELSE IF VP-CHANNEL NOT = 'D'                             00012360
                   MOVE 'VP0003' TO VP-RESULT                           00012370
               ELSE IF VP-AMOUNT < WS-MIN                               00012380
                    OR VP-AMOUNT > WS-MAX                               00012390
                   MOVE 'VP0004' TO VP-RESULT                           00012400
               ELSE                                                     00012410
                   MOVE WS-RATE TO VP-RATE                              00012420
               END-IF END-IF END-IF                                     00012430
             WHEN 087                                                   00012440
               MOVE 398 TO WS-MIN                                       00012450
               MOVE 43544 TO WS-MAX                                     00012460
               MOVE 0.1990 TO WS-RATE                                   00012470
               IF VP-STATE NOT = 'A'                                    00012480
                   MOVE 'VP0002' TO VP-RESULT                           00012490
               ELSE IF VP-CHANNEL NOT = 'S'                             00012500
                   MOVE 'VP0003' TO VP-RESULT                           00012510
               ELSE IF VP-AMOUNT < WS-MIN                               00012520
                    OR VP-AMOUNT > WS-MAX                               00012530
                   MOVE 'VP0004' TO VP-RESULT                           00012540
               ELSE                                                     00012550
                   MOVE WS-RATE TO VP-RATE                              00012560
               END-IF END-IF END-IF                                     00012570
             WHEN 088                                                   00012580
               MOVE 405 TO WS-MIN                                       00012590
               MOVE 43588 TO WS-MAX                                     00012600
               MOVE 0.2001 TO WS-RATE                                   00012610
               IF VP-STATE NOT = 'A'                                    00012620
                   MOVE 'VP0002' TO VP-RESULT                           00012630
               ELSE IF VP-CHANNEL NOT = 'T'                             00012640
                   MOVE 'VP0003' TO VP-RESULT                           00012650
               ELSE IF VP-AMOUNT < WS-MIN                               00012660
                    OR VP-AMOUNT > WS-MAX                               00012670
                   MOVE 'VP0004' TO VP-RESULT                           00012680
               ELSE                                                     00012690
                   MOVE WS-RATE TO VP-RATE                              00012700
               END-IF END-IF END-IF                                     00012710
             WHEN 089                                                   00012720
               MOVE 412 TO WS-MIN                                       00012730
               MOVE 43632 TO WS-MAX                                     00012740
               MOVE 0.2012 TO WS-RATE                                   00012750
               IF VP-STATE NOT = 'A'                                    00012760
                   MOVE 'VP0002' TO VP-RESULT                           00012770
               ELSE IF VP-CHANNEL NOT = 'D'                             00012780
                   MOVE 'VP0003' TO VP-RESULT                           00012790
               ELSE IF VP-AMOUNT < WS-MIN                               00012800
                    OR VP-AMOUNT > WS-MAX                               00012810
                   MOVE 'VP0004' TO VP-RESULT                           00012820
               ELSE                                                     00012830
                   MOVE WS-RATE TO VP-RATE                              00012840
               END-IF END-IF END-IF                                     00012850
             WHEN 090                                                   00012860
               MOVE 419 TO WS-MIN                                       00012870
               MOVE 43676 TO WS-MAX                                     00012880
               MOVE 0.2023 TO WS-RATE                                   00012890
               IF VP-STATE NOT = 'A'                                    00012900
                   MOVE 'VP0002' TO VP-RESULT                           00012910
               ELSE IF VP-CHANNEL NOT = 'S'                             00012920
                   MOVE 'VP0003' TO VP-RESULT                           00012930
               ELSE IF VP-AMOUNT < WS-MIN                               00012940
                    OR VP-AMOUNT > WS-MAX                               00012950
                   MOVE 'VP0004' TO VP-RESULT                           00012960
               ELSE                                                     00012970
                   MOVE WS-RATE TO VP-RATE                              00012980
               END-IF END-IF END-IF                                     00012990
             WHEN 091                                                   00013000
               MOVE 426 TO WS-MIN                                       00013010
               MOVE 43720 TO WS-MAX                                     00013020
               MOVE 0.2034 TO WS-RATE                                   00013030
               IF VP-STATE NOT = 'A'                                    00013040
                   MOVE 'VP0002' TO VP-RESULT                           00013050
               ELSE IF VP-CHANNEL NOT = 'T'                             00013060
                   MOVE 'VP0003' TO VP-RESULT                           00013070
               ELSE IF VP-AMOUNT < WS-MIN                               00013080
                    OR VP-AMOUNT > WS-MAX                               00013090
                   MOVE 'VP0004' TO VP-RESULT                           00013100
               ELSE                                                     00013110
                   MOVE WS-RATE TO VP-RATE                              00013120
               END-IF END-IF END-IF                                     00013130
             WHEN 092                                                   00013140
               MOVE 433 TO WS-MIN                                       00013150
               MOVE 43764 TO WS-MAX                                     00013160
               MOVE 0.2045 TO WS-RATE                                   00013170
               IF VP-STATE NOT = 'A'                                    00013180
                   MOVE 'VP0002' TO VP-RESULT                           00013190
               ELSE IF VP-CHANNEL NOT = 'D'                             00013200
                   MOVE 'VP0003' TO VP-RESULT                           00013210
               ELSE IF VP-AMOUNT < WS-MIN                               00013220
                    OR VP-AMOUNT > WS-MAX                               00013230
                   MOVE 'VP0004' TO VP-RESULT                           00013240
               ELSE                                                     00013250
                   MOVE WS-RATE TO VP-RATE                              00013260
               END-IF END-IF END-IF                                     00013270
             WHEN 093                                                   00013280
               MOVE 440 TO WS-MIN                                       00013290
               MOVE 43808 TO WS-MAX                                     00013300
               MOVE 0.2056 TO WS-RATE                                   00013310
               IF VP-STATE NOT = 'A'                                    00013320
                   MOVE 'VP0002' TO VP-RESULT                           00013330
               ELSE IF VP-CHANNEL NOT = 'S'                             00013340
                   MOVE 'VP0003' TO VP-RESULT                           00013350
               ELSE IF VP-AMOUNT < WS-MIN                               00013360
                    OR VP-AMOUNT > WS-MAX                               00013370
                   MOVE 'VP0004' TO VP-RESULT                           00013380
               ELSE                                                     00013390
                   MOVE WS-RATE TO VP-RATE                              00013400
               END-IF END-IF END-IF                                     00013410
             WHEN 094                                                   00013420
               MOVE 447 TO WS-MIN                                       00013430
               MOVE 43852 TO WS-MAX                                     00013440
               MOVE 0.2067 TO WS-RATE                                   00013450
               IF VP-STATE NOT = 'A'                                    00013460
                   MOVE 'VP0002' TO VP-RESULT                           00013470
               ELSE IF VP-CHANNEL NOT = 'T'                             00013480
                   MOVE 'VP0003' TO VP-RESULT                           00013490
               ELSE IF VP-AMOUNT < WS-MIN                               00013500
                    OR VP-AMOUNT > WS-MAX                               00013510
                   MOVE 'VP0004' TO VP-RESULT                           00013520
               ELSE                                                     00013530
                   MOVE WS-RATE TO VP-RATE                              00013540
               END-IF END-IF END-IF                                     00013550
             WHEN 095                                                   00013560
               MOVE 454 TO WS-MIN                                       00013570
               MOVE 43896 TO WS-MAX                                     00013580
               MOVE 0.2078 TO WS-RATE                                   00013590
               IF VP-STATE NOT = 'A'                                    00013600
                   MOVE 'VP0002' TO VP-RESULT                           00013610
               ELSE IF VP-CHANNEL NOT = 'D'                             00013620
                   MOVE 'VP0003' TO VP-RESULT                           00013630
               ELSE IF VP-AMOUNT < WS-MIN                               00013640
                    OR VP-AMOUNT > WS-MAX                               00013650
                   MOVE 'VP0004' TO VP-RESULT                           00013660
               ELSE                                                     00013670
                   MOVE WS-RATE TO VP-RATE                              00013680
               END-IF END-IF END-IF                                     00013690
             WHEN 096                                                   00013700
               MOVE 461 TO WS-MIN                                       00013710
               MOVE 43940 TO WS-MAX                                     00013720
               MOVE 0.2089 TO WS-RATE                                   00013730
               IF VP-STATE NOT = 'A'                                    00013740
                   MOVE 'VP0002' TO VP-RESULT                           00013750
               ELSE IF VP-CHANNEL NOT = 'S'                             00013760
                   MOVE 'VP0003' TO VP-RESULT                           00013770
               ELSE IF VP-AMOUNT < WS-MIN                               00013780
                    OR VP-AMOUNT > WS-MAX                               00013790
                   MOVE 'VP0004' TO VP-RESULT                           00013800
               ELSE                                                     00013810
                   MOVE WS-RATE TO VP-RATE                              00013820
               END-IF END-IF END-IF                                     00013830
             WHEN 097                                                   00013840
               MOVE 468 TO WS-MIN                                       00013850
               MOVE 43984 TO WS-MAX                                     00013860
               MOVE 0.2100 TO WS-RATE                                   00013870
               IF VP-STATE NOT = 'A'                                    00013880
                   MOVE 'VP0002' TO VP-RESULT                           00013890
               ELSE IF VP-CHANNEL NOT = 'T'                             00013900
                   MOVE 'VP0003' TO VP-RESULT                           00013910
               ELSE IF VP-AMOUNT < WS-MIN                               00013920
                    OR VP-AMOUNT > WS-MAX                               00013930
                   MOVE 'VP0004' TO VP-RESULT                           00013940
               ELSE                                                     00013950
                   MOVE WS-RATE TO VP-RATE                              00013960
               END-IF END-IF END-IF                                     00013970
             WHEN 098                                                   00013980
               MOVE 475 TO WS-MIN                                       00013990
               MOVE 44028 TO WS-MAX                                     00014000
               MOVE 0.2111 TO WS-RATE                                   00014010
               IF VP-STATE NOT = 'A'                                    00014020
                   MOVE 'VP0002' TO VP-RESULT                           00014030
               ELSE IF VP-CHANNEL NOT = 'D'                             00014040
                   MOVE 'VP0003' TO VP-RESULT                           00014050
               ELSE IF VP-AMOUNT < WS-MIN                               00014060
                    OR VP-AMOUNT > WS-MAX                               00014070
                   MOVE 'VP0004' TO VP-RESULT                           00014080
               ELSE                                                     00014090
                   MOVE WS-RATE TO VP-RATE                              00014100
               END-IF END-IF END-IF                                     00014110
             WHEN 099                                                   00014120
               MOVE 482 TO WS-MIN                                       00014130
               MOVE 44072 TO WS-MAX                                     00014140
               MOVE 0.2122 TO WS-RATE                                   00014150
               IF VP-STATE NOT = 'A'                                    00014160
                   MOVE 'VP0002' TO VP-RESULT                           00014170
               ELSE IF VP-CHANNEL NOT = 'S'                             00014180
                   MOVE 'VP0003' TO VP-RESULT                           00014190
               ELSE IF VP-AMOUNT < WS-MIN                               00014200
                    OR VP-AMOUNT > WS-MAX                               00014210
                   MOVE 'VP0004' TO VP-RESULT                           00014220
               ELSE                                                     00014230
                   MOVE WS-RATE TO VP-RATE                              00014240
               END-IF END-IF END-IF                                     00014250
             WHEN 100                                                   00014260
               MOVE 489 TO WS-MIN                                       00014270
               MOVE 44116 TO WS-MAX                                     00014280
               MOVE 0.2133 TO WS-RATE                                   00014290
               IF VP-STATE NOT = 'A'                                    00014300
                   MOVE 'VP0002' TO VP-RESULT                           00014310
               ELSE IF VP-CHANNEL NOT = 'T'                             00014320
                   MOVE 'VP0003' TO VP-RESULT                           00014330
               ELSE IF VP-AMOUNT < WS-MIN                               00014340
                    OR VP-AMOUNT > WS-MAX                               00014350
                   MOVE 'VP0004' TO VP-RESULT                           00014360
               ELSE                                                     00014370
                   MOVE WS-RATE TO VP-RATE                              00014380
               END-IF END-IF END-IF                                     00014390
             WHEN 101                                                   00014400
               MOVE 496 TO WS-MIN                                       00014410
               MOVE 44160 TO WS-MAX                                     00014420
               MOVE 0.2144 TO WS-RATE                                   00014430
               IF VP-STATE NOT = 'A'                                    00014440
                   MOVE 'VP0002' TO VP-RESULT                           00014450
               ELSE IF VP-CHANNEL NOT = 'D'                             00014460
                   MOVE 'VP0003' TO VP-RESULT                           00014470
               ELSE IF VP-AMOUNT < WS-MIN                               00014480
                    OR VP-AMOUNT > WS-MAX                               00014490
                   MOVE 'VP0004' TO VP-RESULT                           00014500
               ELSE                                                     00014510
                   MOVE WS-RATE TO VP-RATE                              00014520
               END-IF END-IF END-IF                                     00014530
             WHEN 102                                                   00014540
               MOVE 503 TO WS-MIN                                       00014550
               MOVE 44204 TO WS-MAX                                     00014560
               MOVE 0.2155 TO WS-RATE                                   00014570
               IF VP-STATE NOT = 'A'                                    00014580
                   MOVE 'VP0002' TO VP-RESULT                           00014590
               ELSE IF VP-CHANNEL NOT = 'S'                             00014600
                   MOVE 'VP0003' TO VP-RESULT                           00014610
               ELSE IF VP-AMOUNT < WS-MIN                               00014620
                    OR VP-AMOUNT > WS-MAX                               00014630
                   MOVE 'VP0004' TO VP-RESULT                           00014640
               ELSE                                                     00014650
                   MOVE WS-RATE TO VP-RATE                              00014660
               END-IF END-IF END-IF                                     00014670
             WHEN 103                                                   00014680
               MOVE 510 TO WS-MIN                                       00014690
               MOVE 44248 TO WS-MAX                                     00014700
               MOVE 0.2166 TO WS-RATE                                   00014710
               IF VP-STATE NOT = 'A'                                    00014720
                   MOVE 'VP0002' TO VP-RESULT                           00014730
               ELSE IF VP-CHANNEL NOT = 'T'                             00014740
                   MOVE 'VP0003' TO VP-RESULT                           00014750
               ELSE IF VP-AMOUNT < WS-MIN                               00014760
                    OR VP-AMOUNT > WS-MAX                               00014770
                   MOVE 'VP0004' TO VP-RESULT                           00014780
               ELSE                                                     00014790
                   MOVE WS-RATE TO VP-RATE                              00014800
               END-IF END-IF END-IF                                     00014810
             WHEN 104                                                   00014820
               MOVE 517 TO WS-MIN                                       00014830
               MOVE 44292 TO WS-MAX                                     00014840
               MOVE 0.2177 TO WS-RATE                                   00014850
               IF VP-STATE NOT = 'A'                                    00014860
                   MOVE 'VP0002' TO VP-RESULT                           00014870
               ELSE IF VP-CHANNEL NOT = 'D'                             00014880
                   MOVE 'VP0003' TO VP-RESULT                           00014890
               ELSE IF VP-AMOUNT < WS-MIN                               00014900
                    OR VP-AMOUNT > WS-MAX                               00014910
                   MOVE 'VP0004' TO VP-RESULT                           00014920
               ELSE                                                     00014930
                   MOVE WS-RATE TO VP-RATE                              00014940
               END-IF END-IF END-IF                                     00014950
             WHEN 105                                                   00014960
               MOVE 524 TO WS-MIN                                       00014970
               MOVE 44336 TO WS-MAX                                     00014980
               MOVE 0.2188 TO WS-RATE                                   00014990
               IF VP-STATE NOT = 'A'                                    00015000
                   MOVE 'VP0002' TO VP-RESULT                           00015010
               ELSE IF VP-CHANNEL NOT = 'S'                             00015020
                   MOVE 'VP0003' TO VP-RESULT                           00015030
               ELSE IF VP-AMOUNT < WS-MIN                               00015040
                    OR VP-AMOUNT > WS-MAX                               00015050
                   MOVE 'VP0004' TO VP-RESULT                           00015060
               ELSE                                                     00015070
                   MOVE WS-RATE TO VP-RATE                              00015080
               END-IF END-IF END-IF                                     00015090
             WHEN OTHER                                                 00015100
               MOVE 'VP0006' TO VP-RESULT                               00015110
           END-EVALUATE.                                                00015120
       2000-PARAMETRO.                                                  00015130
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00015140
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00015150
             FROM SYNTH.AM_POLICY                                       00015160
             WHERE POLICY_ID = :VP-POLICY                               00015170
               AND SEGMENT = :VP-SEGMENT                                00015180
           END-EXEC                                                     00015190
           EVALUATE SQLCODE                                             00015200
             WHEN ZERO                                                  00015210
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00015220
                   MOVE 'VP0004' TO VP-RESULT                           00015230
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00015240
             WHEN 100                                                   00015250
               MOVE 'VP0006' TO VP-RESULT                               00015260
             WHEN OTHER                                                 00015270
               MOVE 'VP0007' TO VP-RESULT                               00015280
           END-EVALUATE.                                                00015290
