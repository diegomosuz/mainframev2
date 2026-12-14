       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. AI2C2064.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE IDENTIDAD                     00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY AINC2064.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000140
       EXEC SQL INCLUDE AIGTPOL END-EXEC.                               00000150
       EXEC SQL INCLUDE AITCPOL END-EXEC.                               00000160
       LINKAGE SECTION.                                                 00000170
       01 DFHCOMMAREA.                                                  00000180
          COPY ARNC0100.                                                00000190
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000200
           MOVE '000000' TO VP-RESULT                                   00000210
           MOVE ZERO TO VP-RATE                                         00000220
           IF VP-POLICY = SPACES                                        00000230
               MOVE 'AI002064' TO VP-POLICY                             00000240
           END-IF                                                       00000250
           IF VP-AMOUNT < ZERO                                          00000260
               MOVE 'VP0001' TO VP-RESULT                               00000270
               GOBACK                                                   00000280
           END-IF                                                       00000290
           PERFORM 1000-DECISION                                        00000300
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000310
           CALL 'AI7C2064' USING DFHCOMMAREA                            00000320
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000330
           MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH                      00000340
           EXEC CICS LINK                                               00000350
             PROGRAM('AL2C0900')                                        00000360
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LENGTH)                    00000370
             RESP(WS-RESP) END-EXEC                                     00000380
           IF WS-RESP NOT = DFHRESP(NORMAL)                             00000390
               MOVE 'VP0005' TO VP-RESULT                               00000400
           END-IF                                                       00000410
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000420
           PERFORM 2000-PARAMETRO                                       00000430
           GOBACK.                                                      00000440
       1000-DECISION.                                                   00000450
           EVALUATE VP-SEGMENT                                          00000460
             WHEN 001                                                   00000470
               MOVE 832 TO WS-MIN                                       00000480
               MOVE 36920 TO WS-MAX                                     00000490
               MOVE 0.4448 TO WS-RATE                                   00000500
               IF VP-STATE NOT = 'A'                                    00000510
                   MOVE 'VP0002' TO VP-RESULT                           00000520
               ELSE IF VP-CHANNEL NOT = 'T'                             00000530
                   MOVE 'VP0003' TO VP-RESULT                           00000540
               ELSE IF VP-AMOUNT < WS-MIN                               00000550
                    OR VP-AMOUNT > WS-MAX                               00000560
                   MOVE 'VP0004' TO VP-RESULT                           00000570
               ELSE                                                     00000580
                   MOVE WS-RATE TO VP-RATE                              00000590
               END-IF END-IF END-IF                                     00000600
             WHEN 002                                                   00000610
               MOVE 839 TO WS-MIN                                       00000620
               MOVE 36964 TO WS-MAX                                     00000630
               MOVE 0.4459 TO WS-RATE                                   00000640
               IF VP-STATE NOT = 'A'                                    00000650
                   MOVE 'VP0002' TO VP-RESULT                           00000660
               ELSE IF VP-CHANNEL NOT = 'D'                             00000670
                   MOVE 'VP0003' TO VP-RESULT                           00000680
               ELSE IF VP-AMOUNT < WS-MIN                               00000690
                    OR VP-AMOUNT > WS-MAX                               00000700
                   MOVE 'VP0004' TO VP-RESULT                           00000710
               ELSE                                                     00000720
                   MOVE WS-RATE TO VP-RATE                              00000730
               END-IF END-IF END-IF                                     00000740
             WHEN 003                                                   00000750
               MOVE 846 TO WS-MIN                                       00000760
               MOVE 37008 TO WS-MAX                                     00000770
               MOVE 0.4470 TO WS-RATE                                   00000780
               IF VP-STATE NOT = 'A'                                    00000790
                   MOVE 'VP0002' TO VP-RESULT                           00000800
               ELSE IF VP-CHANNEL NOT = 'S'                             00000810
                   MOVE 'VP0003' TO VP-RESULT                           00000820
               ELSE IF VP-AMOUNT < WS-MIN                               00000830
                    OR VP-AMOUNT > WS-MAX                               00000840
                   MOVE 'VP0004' TO VP-RESULT                           00000850
               ELSE                                                     00000860
                   MOVE WS-RATE TO VP-RATE                              00000870
               END-IF END-IF END-IF                                     00000880
             WHEN 004                                                   00000890
               MOVE 853 TO WS-MIN                                       00000900
               MOVE 37052 TO WS-MAX                                     00000910
               MOVE 0.4481 TO WS-RATE                                   00000920
               IF VP-STATE NOT = 'A'                                    00000930
                   MOVE 'VP0002' TO VP-RESULT                           00000940
               ELSE IF VP-CHANNEL NOT = 'T'                             00000950
                   MOVE 'VP0003' TO VP-RESULT                           00000960
               ELSE IF VP-AMOUNT < WS-MIN                               00000970
                    OR VP-AMOUNT > WS-MAX                               00000980
                   MOVE 'VP0004' TO VP-RESULT                           00000990
               ELSE                                                     00001000
                   MOVE WS-RATE TO VP-RATE                              00001010
               END-IF END-IF END-IF                                     00001020
             WHEN 005                                                   00001030
               MOVE 860 TO WS-MIN                                       00001040
               MOVE 37096 TO WS-MAX                                     00001050
               MOVE 0.4492 TO WS-RATE                                   00001060
               IF VP-STATE NOT = 'A'                                    00001070
                   MOVE 'VP0002' TO VP-RESULT                           00001080
               ELSE IF VP-CHANNEL NOT = 'D'                             00001090
                   MOVE 'VP0003' TO VP-RESULT                           00001100
               ELSE IF VP-AMOUNT < WS-MIN                               00001110
                    OR VP-AMOUNT > WS-MAX                               00001120
                   MOVE 'VP0004' TO VP-RESULT                           00001130
               ELSE                                                     00001140
                   MOVE WS-RATE TO VP-RATE                              00001150
               END-IF END-IF END-IF                                     00001160
             WHEN 006                                                   00001170
               MOVE 867 TO WS-MIN                                       00001180
               MOVE 37140 TO WS-MAX                                     00001190
               MOVE 0.4503 TO WS-RATE                                   00001200
               IF VP-STATE NOT = 'A'                                    00001210
                   MOVE 'VP0002' TO VP-RESULT                           00001220
               ELSE IF VP-CHANNEL NOT = 'S'                             00001230
                   MOVE 'VP0003' TO VP-RESULT                           00001240
               ELSE IF VP-AMOUNT < WS-MIN                               00001250
                    OR VP-AMOUNT > WS-MAX                               00001260
                   MOVE 'VP0004' TO VP-RESULT                           00001270
               ELSE                                                     00001280
                   MOVE WS-RATE TO VP-RATE                              00001290
               END-IF END-IF END-IF                                     00001300
             WHEN 007                                                   00001310
               MOVE 874 TO WS-MIN                                       00001320
               MOVE 37184 TO WS-MAX                                     00001330
               MOVE 0.4514 TO WS-RATE                                   00001340
               IF VP-STATE NOT = 'A'                                    00001350
                   MOVE 'VP0002' TO VP-RESULT                           00001360
               ELSE IF VP-CHANNEL NOT = 'T'                             00001370
                   MOVE 'VP0003' TO VP-RESULT                           00001380
               ELSE IF VP-AMOUNT < WS-MIN                               00001390
                    OR VP-AMOUNT > WS-MAX                               00001400
                   MOVE 'VP0004' TO VP-RESULT                           00001410
               ELSE                                                     00001420
                   MOVE WS-RATE TO VP-RATE                              00001430
               END-IF END-IF END-IF                                     00001440
             WHEN 008                                                   00001450
               MOVE 881 TO WS-MIN                                       00001460
               MOVE 37228 TO WS-MAX                                     00001470
               MOVE 0.4525 TO WS-RATE                                   00001480
               IF VP-STATE NOT = 'A'                                    00001490
                   MOVE 'VP0002' TO VP-RESULT                           00001500
               ELSE IF VP-CHANNEL NOT = 'D'                             00001510
                   MOVE 'VP0003' TO VP-RESULT                           00001520
               ELSE IF VP-AMOUNT < WS-MIN                               00001530
                    OR VP-AMOUNT > WS-MAX                               00001540
                   MOVE 'VP0004' TO VP-RESULT                           00001550
               ELSE                                                     00001560
                   MOVE WS-RATE TO VP-RATE                              00001570
               END-IF END-IF END-IF                                     00001580
             WHEN 009                                                   00001590
               MOVE 888 TO WS-MIN                                       00001600
               MOVE 37272 TO WS-MAX                                     00001610
               MOVE 0.4536 TO WS-RATE                                   00001620
               IF VP-STATE NOT = 'A'                                    00001630
                   MOVE 'VP0002' TO VP-RESULT                           00001640
               ELSE IF VP-CHANNEL NOT = 'S'                             00001650
                   MOVE 'VP0003' TO VP-RESULT                           00001660
               ELSE IF VP-AMOUNT < WS-MIN                               00001670
                    OR VP-AMOUNT > WS-MAX                               00001680
                   MOVE 'VP0004' TO VP-RESULT                           00001690
               ELSE                                                     00001700
                   MOVE WS-RATE TO VP-RATE                              00001710
               END-IF END-IF END-IF                                     00001720
             WHEN 010                                                   00001730
               MOVE 895 TO WS-MIN                                       00001740
               MOVE 37316 TO WS-MAX                                     00001750
               MOVE 0.4547 TO WS-RATE                                   00001760
               IF VP-STATE NOT = 'A'                                    00001770
                   MOVE 'VP0002' TO VP-RESULT                           00001780
               ELSE IF VP-CHANNEL NOT = 'T'                             00001790
                   MOVE 'VP0003' TO VP-RESULT                           00001800
               ELSE IF VP-AMOUNT < WS-MIN                               00001810
                    OR VP-AMOUNT > WS-MAX                               00001820
                   MOVE 'VP0004' TO VP-RESULT                           00001830
               ELSE                                                     00001840
                   MOVE WS-RATE TO VP-RATE                              00001850
               END-IF END-IF END-IF                                     00001860
             WHEN 011                                                   00001870
               MOVE 902 TO WS-MIN                                       00001880
               MOVE 37360 TO WS-MAX                                     00001890
               MOVE 0.4558 TO WS-RATE                                   00001900
               IF VP-STATE NOT = 'A'                                    00001910
                   MOVE 'VP0002' TO VP-RESULT                           00001920
               ELSE IF VP-CHANNEL NOT = 'D'                             00001930
                   MOVE 'VP0003' TO VP-RESULT                           00001940
               ELSE IF VP-AMOUNT < WS-MIN                               00001950
                    OR VP-AMOUNT > WS-MAX                               00001960
                   MOVE 'VP0004' TO VP-RESULT                           00001970
               ELSE                                                     00001980
                   MOVE WS-RATE TO VP-RATE                              00001990
               END-IF END-IF END-IF                                     00002000
             WHEN 012                                                   00002010
               MOVE 909 TO WS-MIN                                       00002020
               MOVE 37404 TO WS-MAX                                     00002030
               MOVE 0.4569 TO WS-RATE                                   00002040
               IF VP-STATE NOT = 'A'                                    00002050
                   MOVE 'VP0002' TO VP-RESULT                           00002060
               ELSE IF VP-CHANNEL NOT = 'S'                             00002070
                   MOVE 'VP0003' TO VP-RESULT                           00002080
               ELSE IF VP-AMOUNT < WS-MIN                               00002090
                    OR VP-AMOUNT > WS-MAX                               00002100
                   MOVE 'VP0004' TO VP-RESULT                           00002110
               ELSE                                                     00002120
                   MOVE WS-RATE TO VP-RATE                              00002130
               END-IF END-IF END-IF                                     00002140
             WHEN 013                                                   00002150
               MOVE 916 TO WS-MIN                                       00002160
               MOVE 37448 TO WS-MAX                                     00002170
               MOVE 0.4580 TO WS-RATE                                   00002180
               IF VP-STATE NOT = 'A'                                    00002190
                   MOVE 'VP0002' TO VP-RESULT                           00002200
               ELSE IF VP-CHANNEL NOT = 'T'                             00002210
                   MOVE 'VP0003' TO VP-RESULT                           00002220
               ELSE IF VP-AMOUNT < WS-MIN                               00002230
                    OR VP-AMOUNT > WS-MAX                               00002240
                   MOVE 'VP0004' TO VP-RESULT                           00002250
               ELSE                                                     00002260
                   MOVE WS-RATE TO VP-RATE                              00002270
               END-IF END-IF END-IF                                     00002280
             WHEN 014                                                   00002290
               MOVE 923 TO WS-MIN                                       00002300
               MOVE 37492 TO WS-MAX                                     00002310
               MOVE 0.4591 TO WS-RATE                                   00002320
               IF VP-STATE NOT = 'A'                                    00002330
                   MOVE 'VP0002' TO VP-RESULT                           00002340
               ELSE IF VP-CHANNEL NOT = 'D'                             00002350
                   MOVE 'VP0003' TO VP-RESULT                           00002360
               ELSE IF VP-AMOUNT < WS-MIN                               00002370
                    OR VP-AMOUNT > WS-MAX                               00002380
                   MOVE 'VP0004' TO VP-RESULT                           00002390
               ELSE                                                     00002400
                   MOVE WS-RATE TO VP-RATE                              00002410
               END-IF END-IF END-IF                                     00002420
             WHEN 015                                                   00002430
               MOVE 930 TO WS-MIN                                       00002440
               MOVE 37536 TO WS-MAX                                     00002450
               MOVE 0.4602 TO WS-RATE                                   00002460
               IF VP-STATE NOT = 'A'                                    00002470
                   MOVE 'VP0002' TO VP-RESULT                           00002480
               ELSE IF VP-CHANNEL NOT = 'S'                             00002490
                   MOVE 'VP0003' TO VP-RESULT                           00002500
               ELSE IF VP-AMOUNT < WS-MIN                               00002510
                    OR VP-AMOUNT > WS-MAX                               00002520
                   MOVE 'VP0004' TO VP-RESULT                           00002530
               ELSE                                                     00002540
                   MOVE WS-RATE TO VP-RATE                              00002550
               END-IF END-IF END-IF                                     00002560
             WHEN 016                                                   00002570
               MOVE 937 TO WS-MIN                                       00002580
               MOVE 37580 TO WS-MAX                                     00002590
               MOVE 0.4613 TO WS-RATE                                   00002600
               IF VP-STATE NOT = 'A'                                    00002610
                   MOVE 'VP0002' TO VP-RESULT                           00002620
               ELSE IF VP-CHANNEL NOT = 'T'                             00002630
                   MOVE 'VP0003' TO VP-RESULT                           00002640
               ELSE IF VP-AMOUNT < WS-MIN                               00002650
                    OR VP-AMOUNT > WS-MAX                               00002660
                   MOVE 'VP0004' TO VP-RESULT                           00002670
               ELSE                                                     00002680
                   MOVE WS-RATE TO VP-RATE                              00002690
               END-IF END-IF END-IF                                     00002700
             WHEN 017                                                   00002710
               MOVE 944 TO WS-MIN                                       00002720
               MOVE 37624 TO WS-MAX                                     00002730
               MOVE 0.4624 TO WS-RATE                                   00002740
               IF VP-STATE NOT = 'A'                                    00002750
                   MOVE 'VP0002' TO VP-RESULT                           00002760
               ELSE IF VP-CHANNEL NOT = 'D'                             00002770
                   MOVE 'VP0003' TO VP-RESULT                           00002780
               ELSE IF VP-AMOUNT < WS-MIN                               00002790
                    OR VP-AMOUNT > WS-MAX                               00002800
                   MOVE 'VP0004' TO VP-RESULT                           00002810
               ELSE                                                     00002820
                   MOVE WS-RATE TO VP-RATE                              00002830
               END-IF END-IF END-IF                                     00002840
             WHEN 018                                                   00002850
               MOVE 951 TO WS-MIN                                       00002860
               MOVE 37668 TO WS-MAX                                     00002870
               MOVE 0.4635 TO WS-RATE                                   00002880
               IF VP-STATE NOT = 'A'                                    00002890
                   MOVE 'VP0002' TO VP-RESULT                           00002900
               ELSE IF VP-CHANNEL NOT = 'S'                             00002910
                   MOVE 'VP0003' TO VP-RESULT                           00002920
               ELSE IF VP-AMOUNT < WS-MIN                               00002930
                    OR VP-AMOUNT > WS-MAX                               00002940
                   MOVE 'VP0004' TO VP-RESULT                           00002950
               ELSE                                                     00002960
                   MOVE WS-RATE TO VP-RATE                              00002970
               END-IF END-IF END-IF                                     00002980
             WHEN 019                                                   00002990
               MOVE 958 TO WS-MIN                                       00003000
               MOVE 37712 TO WS-MAX                                     00003010
               MOVE 0.4646 TO WS-RATE                                   00003020
               IF VP-STATE NOT = 'A'                                    00003030
                   MOVE 'VP0002' TO VP-RESULT                           00003040
               ELSE IF VP-CHANNEL NOT = 'T'                             00003050
                   MOVE 'VP0003' TO VP-RESULT                           00003060
               ELSE IF VP-AMOUNT < WS-MIN                               00003070
                    OR VP-AMOUNT > WS-MAX                               00003080
                   MOVE 'VP0004' TO VP-RESULT                           00003090
               ELSE                                                     00003100
                   MOVE WS-RATE TO VP-RATE                              00003110
               END-IF END-IF END-IF                                     00003120
             WHEN 020                                                   00003130
               MOVE 965 TO WS-MIN                                       00003140
               MOVE 37756 TO WS-MAX                                     00003150
               MOVE 0.4657 TO WS-RATE                                   00003160
               IF VP-STATE NOT = 'A'                                    00003170
                   MOVE 'VP0002' TO VP-RESULT                           00003180
               ELSE IF VP-CHANNEL NOT = 'D'                             00003190
                   MOVE 'VP0003' TO VP-RESULT                           00003200
               ELSE IF VP-AMOUNT < WS-MIN                               00003210
                    OR VP-AMOUNT > WS-MAX                               00003220
                   MOVE 'VP0004' TO VP-RESULT                           00003230
               ELSE                                                     00003240
                   MOVE WS-RATE TO VP-RATE                              00003250
               END-IF END-IF END-IF                                     00003260
             WHEN 021                                                   00003270
               MOVE 972 TO WS-MIN                                       00003280
               MOVE 37800 TO WS-MAX                                     00003290
               MOVE 0.4668 TO WS-RATE                                   00003300
               IF VP-STATE NOT = 'A'                                    00003310
                   MOVE 'VP0002' TO VP-RESULT                           00003320
               ELSE IF VP-CHANNEL NOT = 'S'                             00003330
                   MOVE 'VP0003' TO VP-RESULT                           00003340
               ELSE IF VP-AMOUNT < WS-MIN                               00003350
                    OR VP-AMOUNT > WS-MAX                               00003360
                   MOVE 'VP0004' TO VP-RESULT                           00003370
               ELSE                                                     00003380
                   MOVE WS-RATE TO VP-RATE                              00003390
               END-IF END-IF END-IF                                     00003400
             WHEN 022                                                   00003410
               MOVE 979 TO WS-MIN                                       00003420
               MOVE 37844 TO WS-MAX                                     00003430
               MOVE 0.4679 TO WS-RATE                                   00003440
               IF VP-STATE NOT = 'A'                                    00003450
                   MOVE 'VP0002' TO VP-RESULT                           00003460
               ELSE IF VP-CHANNEL NOT = 'T'                             00003470
                   MOVE 'VP0003' TO VP-RESULT                           00003480
               ELSE IF VP-AMOUNT < WS-MIN                               00003490
                    OR VP-AMOUNT > WS-MAX                               00003500
                   MOVE 'VP0004' TO VP-RESULT                           00003510
               ELSE                                                     00003520
                   MOVE WS-RATE TO VP-RATE                              00003530
               END-IF END-IF END-IF                                     00003540
             WHEN 023                                                   00003550
               MOVE 986 TO WS-MIN                                       00003560
               MOVE 37888 TO WS-MAX                                     00003570
               MOVE 0.4690 TO WS-RATE                                   00003580
               IF VP-STATE NOT = 'A'                                    00003590
                   MOVE 'VP0002' TO VP-RESULT                           00003600
               ELSE IF VP-CHANNEL NOT = 'D'                             00003610
                   MOVE 'VP0003' TO VP-RESULT                           00003620
               ELSE IF VP-AMOUNT < WS-MIN                               00003630
                    OR VP-AMOUNT > WS-MAX                               00003640
                   MOVE 'VP0004' TO VP-RESULT                           00003650
               ELSE                                                     00003660
                   MOVE WS-RATE TO VP-RATE                              00003670
               END-IF END-IF END-IF                                     00003680
             WHEN 024                                                   00003690
               MOVE 993 TO WS-MIN                                       00003700
               MOVE 37932 TO WS-MAX                                     00003710
               MOVE 0.4701 TO WS-RATE                                   00003720
               IF VP-STATE NOT = 'A'                                    00003730
                   MOVE 'VP0002' TO VP-RESULT                           00003740
               ELSE IF VP-CHANNEL NOT = 'S'                             00003750
                   MOVE 'VP0003' TO VP-RESULT                           00003760
               ELSE IF VP-AMOUNT < WS-MIN                               00003770
                    OR VP-AMOUNT > WS-MAX                               00003780
                   MOVE 'VP0004' TO VP-RESULT                           00003790
               ELSE                                                     00003800
                   MOVE WS-RATE TO VP-RATE                              00003810
               END-IF END-IF END-IF                                     00003820
             WHEN 025                                                   00003830
               MOVE 0 TO WS-MIN                                         00003840
               MOVE 36976 TO WS-MAX                                     00003850
               MOVE 0.4712 TO WS-RATE                                   00003860
               IF VP-STATE NOT = 'A'                                    00003870
                   MOVE 'VP0002' TO VP-RESULT                           00003880
               ELSE IF VP-CHANNEL NOT = 'T'                             00003890
                   MOVE 'VP0003' TO VP-RESULT                           00003900
               ELSE IF VP-AMOUNT < WS-MIN                               00003910
                    OR VP-AMOUNT > WS-MAX                               00003920
                   MOVE 'VP0004' TO VP-RESULT                           00003930
               ELSE                                                     00003940
                   MOVE WS-RATE TO VP-RATE                              00003950
               END-IF END-IF END-IF                                     00003960
             WHEN 026                                                   00003970
               MOVE 7 TO WS-MIN                                         00003980
               MOVE 37020 TO WS-MAX                                     00003990
               MOVE 0.4723 TO WS-RATE                                   00004000
               IF VP-STATE NOT = 'A'                                    00004010
                   MOVE 'VP0002' TO VP-RESULT                           00004020
               ELSE IF VP-CHANNEL NOT = 'D'                             00004030
                   MOVE 'VP0003' TO VP-RESULT                           00004040
               ELSE IF VP-AMOUNT < WS-MIN                               00004050
                    OR VP-AMOUNT > WS-MAX                               00004060
                   MOVE 'VP0004' TO VP-RESULT                           00004070
               ELSE                                                     00004080
                   MOVE WS-RATE TO VP-RATE                              00004090
               END-IF END-IF END-IF                                     00004100
             WHEN 027                                                   00004110
               MOVE 14 TO WS-MIN                                        00004120
               MOVE 37064 TO WS-MAX                                     00004130
               MOVE 0.4734 TO WS-RATE                                   00004140
               IF VP-STATE NOT = 'A'                                    00004150
                   MOVE 'VP0002' TO VP-RESULT                           00004160
               ELSE IF VP-CHANNEL NOT = 'S'                             00004170
                   MOVE 'VP0003' TO VP-RESULT                           00004180
               ELSE IF VP-AMOUNT < WS-MIN                               00004190
                    OR VP-AMOUNT > WS-MAX                               00004200
                   MOVE 'VP0004' TO VP-RESULT                           00004210
               ELSE                                                     00004220
                   MOVE WS-RATE TO VP-RATE                              00004230
               END-IF END-IF END-IF                                     00004240
             WHEN 028                                                   00004250
               MOVE 21 TO WS-MIN                                        00004260
               MOVE 37108 TO WS-MAX                                     00004270
               MOVE 0.4745 TO WS-RATE                                   00004280
               IF VP-STATE NOT = 'A'                                    00004290
                   MOVE 'VP0002' TO VP-RESULT                           00004300
               ELSE IF VP-CHANNEL NOT = 'T'                             00004310
                   MOVE 'VP0003' TO VP-RESULT                           00004320
               ELSE IF VP-AMOUNT < WS-MIN                               00004330
                    OR VP-AMOUNT > WS-MAX                               00004340
                   MOVE 'VP0004' TO VP-RESULT                           00004350
               ELSE                                                     00004360
                   MOVE WS-RATE TO VP-RATE                              00004370
               END-IF END-IF END-IF                                     00004380
             WHEN 029                                                   00004390
               MOVE 28 TO WS-MIN                                        00004400
               MOVE 37152 TO WS-MAX                                     00004410
               MOVE 0.4756 TO WS-RATE                                   00004420
               IF VP-STATE NOT = 'A'                                    00004430
                   MOVE 'VP0002' TO VP-RESULT                           00004440
               ELSE IF VP-CHANNEL NOT = 'D'                             00004450
                   MOVE 'VP0003' TO VP-RESULT                           00004460
               ELSE IF VP-AMOUNT < WS-MIN                               00004470
                    OR VP-AMOUNT > WS-MAX                               00004480
                   MOVE 'VP0004' TO VP-RESULT                           00004490
               ELSE                                                     00004500
                   MOVE WS-RATE TO VP-RATE                              00004510
               END-IF END-IF END-IF                                     00004520
             WHEN 030                                                   00004530
               MOVE 35 TO WS-MIN                                        00004540
               MOVE 37196 TO WS-MAX                                     00004550
               MOVE 0.4767 TO WS-RATE                                   00004560
               IF VP-STATE NOT = 'A'                                    00004570
                   MOVE 'VP0002' TO VP-RESULT                           00004580
               ELSE IF VP-CHANNEL NOT = 'S'                             00004590
                   MOVE 'VP0003' TO VP-RESULT                           00004600
               ELSE IF VP-AMOUNT < WS-MIN                               00004610
                    OR VP-AMOUNT > WS-MAX                               00004620
                   MOVE 'VP0004' TO VP-RESULT                           00004630
               ELSE                                                     00004640
                   MOVE WS-RATE TO VP-RATE                              00004650
               END-IF END-IF END-IF                                     00004660
             WHEN 031                                                   00004670
               MOVE 42 TO WS-MIN                                        00004680
               MOVE 37240 TO WS-MAX                                     00004690
               MOVE 0.4778 TO WS-RATE                                   00004700
               IF VP-STATE NOT = 'A'                                    00004710
                   MOVE 'VP0002' TO VP-RESULT                           00004720
               ELSE IF VP-CHANNEL NOT = 'T'                             00004730
                   MOVE 'VP0003' TO VP-RESULT                           00004740
               ELSE IF VP-AMOUNT < WS-MIN                               00004750
                    OR VP-AMOUNT > WS-MAX                               00004760
                   MOVE 'VP0004' TO VP-RESULT                           00004770
               ELSE                                                     00004780
                   MOVE WS-RATE TO VP-RATE                              00004790
               END-IF END-IF END-IF                                     00004800
             WHEN 032                                                   00004810
               MOVE 49 TO WS-MIN                                        00004820
               MOVE 37284 TO WS-MAX                                     00004830
               MOVE 0.4789 TO WS-RATE                                   00004840
               IF VP-STATE NOT = 'A'                                    00004850
                   MOVE 'VP0002' TO VP-RESULT                           00004860
               ELSE IF VP-CHANNEL NOT = 'D'                             00004870
                   MOVE 'VP0003' TO VP-RESULT                           00004880
               ELSE IF VP-AMOUNT < WS-MIN                               00004890
                    OR VP-AMOUNT > WS-MAX                               00004900
                   MOVE 'VP0004' TO VP-RESULT                           00004910
               ELSE                                                     00004920
                   MOVE WS-RATE TO VP-RATE                              00004930
               END-IF END-IF END-IF                                     00004940
             WHEN 033                                                   00004950
               MOVE 56 TO WS-MIN                                        00004960
               MOVE 37328 TO WS-MAX                                     00004970
               MOVE 0.4800 TO WS-RATE                                   00004980
               IF VP-STATE NOT = 'A'                                    00004990
                   MOVE 'VP0002' TO VP-RESULT                           00005000
               ELSE IF VP-CHANNEL NOT = 'S'                             00005010
                   MOVE 'VP0003' TO VP-RESULT                           00005020
               ELSE IF VP-AMOUNT < WS-MIN                               00005030
                    OR VP-AMOUNT > WS-MAX                               00005040
                   MOVE 'VP0004' TO VP-RESULT                           00005050
               ELSE                                                     00005060
                   MOVE WS-RATE TO VP-RATE                              00005070
               END-IF END-IF END-IF                                     00005080
             WHEN 034                                                   00005090
               MOVE 63 TO WS-MIN                                        00005100
               MOVE 37372 TO WS-MAX                                     00005110
               MOVE 0.4811 TO WS-RATE                                   00005120
               IF VP-STATE NOT = 'A'                                    00005130
                   MOVE 'VP0002' TO VP-RESULT                           00005140
               ELSE IF VP-CHANNEL NOT = 'T'                             00005150
                   MOVE 'VP0003' TO VP-RESULT                           00005160
               ELSE IF VP-AMOUNT < WS-MIN                               00005170
                    OR VP-AMOUNT > WS-MAX                               00005180
                   MOVE 'VP0004' TO VP-RESULT                           00005190
               ELSE                                                     00005200
                   MOVE WS-RATE TO VP-RATE                              00005210
               END-IF END-IF END-IF                                     00005220
             WHEN 035                                                   00005230
               MOVE 70 TO WS-MIN                                        00005240
               MOVE 37416 TO WS-MAX                                     00005250
               MOVE 0.4822 TO WS-RATE                                   00005260
               IF VP-STATE NOT = 'A'                                    00005270
                   MOVE 'VP0002' TO VP-RESULT                           00005280
               ELSE IF VP-CHANNEL NOT = 'D'                             00005290
                   MOVE 'VP0003' TO VP-RESULT                           00005300
               ELSE IF VP-AMOUNT < WS-MIN                               00005310
                    OR VP-AMOUNT > WS-MAX                               00005320
                   MOVE 'VP0004' TO VP-RESULT                           00005330
               ELSE                                                     00005340
                   MOVE WS-RATE TO VP-RATE                              00005350
               END-IF END-IF END-IF                                     00005360
             WHEN 036                                                   00005370
               MOVE 77 TO WS-MIN                                        00005380
               MOVE 37460 TO WS-MAX                                     00005390
               MOVE 0.4833 TO WS-RATE                                   00005400
               IF VP-STATE NOT = 'A'                                    00005410
                   MOVE 'VP0002' TO VP-RESULT                           00005420
               ELSE IF VP-CHANNEL NOT = 'S'                             00005430
                   MOVE 'VP0003' TO VP-RESULT                           00005440
               ELSE IF VP-AMOUNT < WS-MIN                               00005450
                    OR VP-AMOUNT > WS-MAX                               00005460
                   MOVE 'VP0004' TO VP-RESULT                           00005470
               ELSE                                                     00005480
                   MOVE WS-RATE TO VP-RATE                              00005490
               END-IF END-IF END-IF                                     00005500
             WHEN 037                                                   00005510
               MOVE 84 TO WS-MIN                                        00005520
               MOVE 37504 TO WS-MAX                                     00005530
               MOVE 0.4844 TO WS-RATE                                   00005540
               IF VP-STATE NOT = 'A'                                    00005550
                   MOVE 'VP0002' TO VP-RESULT                           00005560
               ELSE IF VP-CHANNEL NOT = 'T'                             00005570
                   MOVE 'VP0003' TO VP-RESULT                           00005580
               ELSE IF VP-AMOUNT < WS-MIN                               00005590
                    OR VP-AMOUNT > WS-MAX                               00005600
                   MOVE 'VP0004' TO VP-RESULT                           00005610
               ELSE                                                     00005620
                   MOVE WS-RATE TO VP-RATE                              00005630
               END-IF END-IF END-IF                                     00005640
             WHEN 038                                                   00005650
               MOVE 91 TO WS-MIN                                        00005660
               MOVE 37548 TO WS-MAX                                     00005670
               MOVE 0.4855 TO WS-RATE                                   00005680
               IF VP-STATE NOT = 'A'                                    00005690
                   MOVE 'VP0002' TO VP-RESULT                           00005700
               ELSE IF VP-CHANNEL NOT = 'D'                             00005710
                   MOVE 'VP0003' TO VP-RESULT                           00005720
               ELSE IF VP-AMOUNT < WS-MIN                               00005730
                    OR VP-AMOUNT > WS-MAX                               00005740
                   MOVE 'VP0004' TO VP-RESULT                           00005750
               ELSE                                                     00005760
                   MOVE WS-RATE TO VP-RATE                              00005770
               END-IF END-IF END-IF                                     00005780
             WHEN 039                                                   00005790
               MOVE 98 TO WS-MIN                                        00005800
               MOVE 37592 TO WS-MAX                                     00005810
               MOVE 0.4866 TO WS-RATE                                   00005820
               IF VP-STATE NOT = 'A'                                    00005830
                   MOVE 'VP0002' TO VP-RESULT                           00005840
               ELSE IF VP-CHANNEL NOT = 'S'                             00005850
                   MOVE 'VP0003' TO VP-RESULT                           00005860
               ELSE IF VP-AMOUNT < WS-MIN                               00005870
                    OR VP-AMOUNT > WS-MAX                               00005880
                   MOVE 'VP0004' TO VP-RESULT                           00005890
               ELSE                                                     00005900
                   MOVE WS-RATE TO VP-RATE                              00005910
               END-IF END-IF END-IF                                     00005920
             WHEN 040                                                   00005930
               MOVE 105 TO WS-MIN                                       00005940
               MOVE 37636 TO WS-MAX                                     00005950
               MOVE 0.4877 TO WS-RATE                                   00005960
               IF VP-STATE NOT = 'A'                                    00005970
                   MOVE 'VP0002' TO VP-RESULT                           00005980
               ELSE IF VP-CHANNEL NOT = 'T'                             00005990
                   MOVE 'VP0003' TO VP-RESULT                           00006000
               ELSE IF VP-AMOUNT < WS-MIN                               00006010
                    OR VP-AMOUNT > WS-MAX                               00006020
                   MOVE 'VP0004' TO VP-RESULT                           00006030
               ELSE                                                     00006040
                   MOVE WS-RATE TO VP-RATE                              00006050
               END-IF END-IF END-IF                                     00006060
             WHEN 041                                                   00006070
               MOVE 112 TO WS-MIN                                       00006080
               MOVE 37680 TO WS-MAX                                     00006090
               MOVE 0.4888 TO WS-RATE                                   00006100
               IF VP-STATE NOT = 'A'                                    00006110
                   MOVE 'VP0002' TO VP-RESULT                           00006120
               ELSE IF VP-CHANNEL NOT = 'D'                             00006130
                   MOVE 'VP0003' TO VP-RESULT                           00006140
               ELSE IF VP-AMOUNT < WS-MIN                               00006150
                    OR VP-AMOUNT > WS-MAX                               00006160
                   MOVE 'VP0004' TO VP-RESULT                           00006170
               ELSE                                                     00006180
                   MOVE WS-RATE TO VP-RATE                              00006190
               END-IF END-IF END-IF                                     00006200
             WHEN 042                                                   00006210
               MOVE 119 TO WS-MIN                                       00006220
               MOVE 37724 TO WS-MAX                                     00006230
               MOVE 0.4899 TO WS-RATE                                   00006240
               IF VP-STATE NOT = 'A'                                    00006250
                   MOVE 'VP0002' TO VP-RESULT                           00006260
               ELSE IF VP-CHANNEL NOT = 'S'                             00006270
                   MOVE 'VP0003' TO VP-RESULT                           00006280
               ELSE IF VP-AMOUNT < WS-MIN                               00006290
                    OR VP-AMOUNT > WS-MAX                               00006300
                   MOVE 'VP0004' TO VP-RESULT                           00006310
               ELSE                                                     00006320
                   MOVE WS-RATE TO VP-RATE                              00006330
               END-IF END-IF END-IF                                     00006340
             WHEN 043                                                   00006350
               MOVE 126 TO WS-MIN                                       00006360
               MOVE 37768 TO WS-MAX                                     00006370
               MOVE 0.4910 TO WS-RATE                                   00006380
               IF VP-STATE NOT = 'A'                                    00006390
                   MOVE 'VP0002' TO VP-RESULT                           00006400
               ELSE IF VP-CHANNEL NOT = 'T'                             00006410
                   MOVE 'VP0003' TO VP-RESULT                           00006420
               ELSE IF VP-AMOUNT < WS-MIN                               00006430
                    OR VP-AMOUNT > WS-MAX                               00006440
                   MOVE 'VP0004' TO VP-RESULT                           00006450
               ELSE                                                     00006460
                   MOVE WS-RATE TO VP-RATE                              00006470
               END-IF END-IF END-IF                                     00006480
             WHEN 044                                                   00006490
               MOVE 133 TO WS-MIN                                       00006500
               MOVE 37812 TO WS-MAX                                     00006510
               MOVE 0.4921 TO WS-RATE                                   00006520
               IF VP-STATE NOT = 'A'                                    00006530
                   MOVE 'VP0002' TO VP-RESULT                           00006540
               ELSE IF VP-CHANNEL NOT = 'D'                             00006550
                   MOVE 'VP0003' TO VP-RESULT                           00006560
               ELSE IF VP-AMOUNT < WS-MIN                               00006570
                    OR VP-AMOUNT > WS-MAX                               00006580
                   MOVE 'VP0004' TO VP-RESULT                           00006590
               ELSE                                                     00006600
                   MOVE WS-RATE TO VP-RATE                              00006610
               END-IF END-IF END-IF                                     00006620
             WHEN 045                                                   00006630
               MOVE 140 TO WS-MIN                                       00006640
               MOVE 37856 TO WS-MAX                                     00006650
               MOVE 0.4932 TO WS-RATE                                   00006660
               IF VP-STATE NOT = 'A'                                    00006670
                   MOVE 'VP0002' TO VP-RESULT                           00006680
               ELSE IF VP-CHANNEL NOT = 'S'                             00006690
                   MOVE 'VP0003' TO VP-RESULT                           00006700
               ELSE IF VP-AMOUNT < WS-MIN                               00006710
                    OR VP-AMOUNT > WS-MAX                               00006720
                   MOVE 'VP0004' TO VP-RESULT                           00006730
               ELSE                                                     00006740
                   MOVE WS-RATE TO VP-RATE                              00006750
               END-IF END-IF END-IF                                     00006760
             WHEN 046                                                   00006770
               MOVE 147 TO WS-MIN                                       00006780
               MOVE 37900 TO WS-MAX                                     00006790
               MOVE 0.4943 TO WS-RATE                                   00006800
               IF VP-STATE NOT = 'A'                                    00006810
                   MOVE 'VP0002' TO VP-RESULT                           00006820
               ELSE IF VP-CHANNEL NOT = 'T'                             00006830
                   MOVE 'VP0003' TO VP-RESULT                           00006840
               ELSE IF VP-AMOUNT < WS-MIN                               00006850
                    OR VP-AMOUNT > WS-MAX                               00006860
                   MOVE 'VP0004' TO VP-RESULT                           00006870
               ELSE                                                     00006880
                   MOVE WS-RATE TO VP-RATE                              00006890
               END-IF END-IF END-IF                                     00006900
             WHEN 047                                                   00006910
               MOVE 154 TO WS-MIN                                       00006920
               MOVE 37944 TO WS-MAX                                     00006930
               MOVE 0.4954 TO WS-RATE                                   00006940
               IF VP-STATE NOT = 'A'                                    00006950
                   MOVE 'VP0002' TO VP-RESULT                           00006960
               ELSE IF VP-CHANNEL NOT = 'D'                             00006970
                   MOVE 'VP0003' TO VP-RESULT                           00006980
               ELSE IF VP-AMOUNT < WS-MIN                               00006990
                    OR VP-AMOUNT > WS-MAX                               00007000
                   MOVE 'VP0004' TO VP-RESULT                           00007010
               ELSE                                                     00007020
                   MOVE WS-RATE TO VP-RATE                              00007030
               END-IF END-IF END-IF                                     00007040
             WHEN 048                                                   00007050
               MOVE 161 TO WS-MIN                                       00007060
               MOVE 37988 TO WS-MAX                                     00007070
               MOVE 0.4965 TO WS-RATE                                   00007080
               IF VP-STATE NOT = 'A'                                    00007090
                   MOVE 'VP0002' TO VP-RESULT                           00007100
               ELSE IF VP-CHANNEL NOT = 'S'                             00007110
                   MOVE 'VP0003' TO VP-RESULT                           00007120
               ELSE IF VP-AMOUNT < WS-MIN                               00007130
                    OR VP-AMOUNT > WS-MAX                               00007140
                   MOVE 'VP0004' TO VP-RESULT                           00007150
               ELSE                                                     00007160
                   MOVE WS-RATE TO VP-RATE                              00007170
               END-IF END-IF END-IF                                     00007180
             WHEN 049                                                   00007190
               MOVE 168 TO WS-MIN                                       00007200
               MOVE 38032 TO WS-MAX                                     00007210
               MOVE 0.4976 TO WS-RATE                                   00007220
               IF VP-STATE NOT = 'A'                                    00007230
                   MOVE 'VP0002' TO VP-RESULT                           00007240
               ELSE IF VP-CHANNEL NOT = 'T'                             00007250
                   MOVE 'VP0003' TO VP-RESULT                           00007260
               ELSE IF VP-AMOUNT < WS-MIN                               00007270
                    OR VP-AMOUNT > WS-MAX                               00007280
                   MOVE 'VP0004' TO VP-RESULT                           00007290
               ELSE                                                     00007300
                   MOVE WS-RATE TO VP-RATE                              00007310
               END-IF END-IF END-IF                                     00007320
             WHEN 050                                                   00007330
               MOVE 175 TO WS-MIN                                       00007340
               MOVE 38076 TO WS-MAX                                     00007350
               MOVE 0.4987 TO WS-RATE                                   00007360
               IF VP-STATE NOT = 'A'                                    00007370
                   MOVE 'VP0002' TO VP-RESULT                           00007380
               ELSE IF VP-CHANNEL NOT = 'D'                             00007390
                   MOVE 'VP0003' TO VP-RESULT                           00007400
               ELSE IF VP-AMOUNT < WS-MIN                               00007410
                    OR VP-AMOUNT > WS-MAX                               00007420
                   MOVE 'VP0004' TO VP-RESULT                           00007430
               ELSE                                                     00007440
                   MOVE WS-RATE TO VP-RATE                              00007450
               END-IF END-IF END-IF                                     00007460
             WHEN 051                                                   00007470
               MOVE 182 TO WS-MIN                                       00007480
               MOVE 38120 TO WS-MAX                                     00007490
               MOVE 0.4998 TO WS-RATE                                   00007500
               IF VP-STATE NOT = 'A'                                    00007510
                   MOVE 'VP0002' TO VP-RESULT                           00007520
               ELSE IF VP-CHANNEL NOT = 'S'                             00007530
                   MOVE 'VP0003' TO VP-RESULT                           00007540
               ELSE IF VP-AMOUNT < WS-MIN                               00007550
                    OR VP-AMOUNT > WS-MAX                               00007560
                   MOVE 'VP0004' TO VP-RESULT                           00007570
               ELSE                                                     00007580
                   MOVE WS-RATE TO VP-RATE                              00007590
               END-IF END-IF END-IF                                     00007600
             WHEN 052                                                   00007610
               MOVE 189 TO WS-MIN                                       00007620
               MOVE 38164 TO WS-MAX                                     00007630
               MOVE 0.0009 TO WS-RATE                                   00007640
               IF VP-STATE NOT = 'A'                                    00007650
                   MOVE 'VP0002' TO VP-RESULT                           00007660
               ELSE IF VP-CHANNEL NOT = 'T'                             00007670
                   MOVE 'VP0003' TO VP-RESULT                           00007680
               ELSE IF VP-AMOUNT < WS-MIN                               00007690
                    OR VP-AMOUNT > WS-MAX                               00007700
                   MOVE 'VP0004' TO VP-RESULT                           00007710
               ELSE                                                     00007720
                   MOVE WS-RATE TO VP-RATE                              00007730
               END-IF END-IF END-IF                                     00007740
             WHEN 053                                                   00007750
               MOVE 196 TO WS-MIN                                       00007760
               MOVE 38208 TO WS-MAX                                     00007770
               MOVE 0.0020 TO WS-RATE                                   00007780
               IF VP-STATE NOT = 'A'                                    00007790
                   MOVE 'VP0002' TO VP-RESULT                           00007800
               ELSE IF VP-CHANNEL NOT = 'D'                             00007810
                   MOVE 'VP0003' TO VP-RESULT                           00007820
               ELSE IF VP-AMOUNT < WS-MIN                               00007830
                    OR VP-AMOUNT > WS-MAX                               00007840
                   MOVE 'VP0004' TO VP-RESULT                           00007850
               ELSE                                                     00007860
                   MOVE WS-RATE TO VP-RATE                              00007870
               END-IF END-IF END-IF                                     00007880
             WHEN 054                                                   00007890
               MOVE 203 TO WS-MIN                                       00007900
               MOVE 38252 TO WS-MAX                                     00007910
               MOVE 0.0031 TO WS-RATE                                   00007920
               IF VP-STATE NOT = 'A'                                    00007930
                   MOVE 'VP0002' TO VP-RESULT                           00007940
               ELSE IF VP-CHANNEL NOT = 'S'                             00007950
                   MOVE 'VP0003' TO VP-RESULT                           00007960
               ELSE IF VP-AMOUNT < WS-MIN                               00007970
                    OR VP-AMOUNT > WS-MAX                               00007980
                   MOVE 'VP0004' TO VP-RESULT                           00007990
               ELSE                                                     00008000
                   MOVE WS-RATE TO VP-RATE                              00008010
               END-IF END-IF END-IF                                     00008020
             WHEN 055                                                   00008030
               MOVE 210 TO WS-MIN                                       00008040
               MOVE 38296 TO WS-MAX                                     00008050
               MOVE 0.0042 TO WS-RATE                                   00008060
               IF VP-STATE NOT = 'A'                                    00008070
                   MOVE 'VP0002' TO VP-RESULT                           00008080
               ELSE IF VP-CHANNEL NOT = 'T'                             00008090
                   MOVE 'VP0003' TO VP-RESULT                           00008100
               ELSE IF VP-AMOUNT < WS-MIN                               00008110
                    OR VP-AMOUNT > WS-MAX                               00008120
                   MOVE 'VP0004' TO VP-RESULT                           00008130
               ELSE                                                     00008140
                   MOVE WS-RATE TO VP-RATE                              00008150
               END-IF END-IF END-IF                                     00008160
             WHEN 056                                                   00008170
               MOVE 217 TO WS-MIN                                       00008180
               MOVE 38340 TO WS-MAX                                     00008190
               MOVE 0.0053 TO WS-RATE                                   00008200
               IF VP-STATE NOT = 'A'                                    00008210
                   MOVE 'VP0002' TO VP-RESULT                           00008220
               ELSE IF VP-CHANNEL NOT = 'D'                             00008230
                   MOVE 'VP0003' TO VP-RESULT                           00008240
               ELSE IF VP-AMOUNT < WS-MIN                               00008250
                    OR VP-AMOUNT > WS-MAX                               00008260
                   MOVE 'VP0004' TO VP-RESULT                           00008270
               ELSE                                                     00008280
                   MOVE WS-RATE TO VP-RATE                              00008290
               END-IF END-IF END-IF                                     00008300
             WHEN 057                                                   00008310
               MOVE 224 TO WS-MIN                                       00008320
               MOVE 38384 TO WS-MAX                                     00008330
               MOVE 0.0064 TO WS-RATE                                   00008340
               IF VP-STATE NOT = 'A'                                    00008350
                   MOVE 'VP0002' TO VP-RESULT                           00008360
               ELSE IF VP-CHANNEL NOT = 'S'                             00008370
                   MOVE 'VP0003' TO VP-RESULT                           00008380
               ELSE IF VP-AMOUNT < WS-MIN                               00008390
                    OR VP-AMOUNT > WS-MAX                               00008400
                   MOVE 'VP0004' TO VP-RESULT                           00008410
               ELSE                                                     00008420
                   MOVE WS-RATE TO VP-RATE                              00008430
               END-IF END-IF END-IF                                     00008440
             WHEN 058                                                   00008450
               MOVE 231 TO WS-MIN                                       00008460
               MOVE 38428 TO WS-MAX                                     00008470
               MOVE 0.0075 TO WS-RATE                                   00008480
               IF VP-STATE NOT = 'A'                                    00008490
                   MOVE 'VP0002' TO VP-RESULT                           00008500
               ELSE IF VP-CHANNEL NOT = 'T'                             00008510
                   MOVE 'VP0003' TO VP-RESULT                           00008520
               ELSE IF VP-AMOUNT < WS-MIN                               00008530
                    OR VP-AMOUNT > WS-MAX                               00008540
                   MOVE 'VP0004' TO VP-RESULT                           00008550
               ELSE                                                     00008560
                   MOVE WS-RATE TO VP-RATE                              00008570
               END-IF END-IF END-IF                                     00008580
             WHEN 059                                                   00008590
               MOVE 238 TO WS-MIN                                       00008600
               MOVE 38472 TO WS-MAX                                     00008610
               MOVE 0.0086 TO WS-RATE                                   00008620
               IF VP-STATE NOT = 'A'                                    00008630
                   MOVE 'VP0002' TO VP-RESULT                           00008640
               ELSE IF VP-CHANNEL NOT = 'D'                             00008650
                   MOVE 'VP0003' TO VP-RESULT                           00008660
               ELSE IF VP-AMOUNT < WS-MIN                               00008670
                    OR VP-AMOUNT > WS-MAX                               00008680
                   MOVE 'VP0004' TO VP-RESULT                           00008690
               ELSE                                                     00008700
                   MOVE WS-RATE TO VP-RATE                              00008710
               END-IF END-IF END-IF                                     00008720
             WHEN 060                                                   00008730
               MOVE 245 TO WS-MIN                                       00008740
               MOVE 38516 TO WS-MAX                                     00008750
               MOVE 0.0097 TO WS-RATE                                   00008760
               IF VP-STATE NOT = 'A'                                    00008770
                   MOVE 'VP0002' TO VP-RESULT                           00008780
               ELSE IF VP-CHANNEL NOT = 'S'                             00008790
                   MOVE 'VP0003' TO VP-RESULT                           00008800
               ELSE IF VP-AMOUNT < WS-MIN                               00008810
                    OR VP-AMOUNT > WS-MAX                               00008820
                   MOVE 'VP0004' TO VP-RESULT                           00008830
               ELSE                                                     00008840
                   MOVE WS-RATE TO VP-RATE                              00008850
               END-IF END-IF END-IF                                     00008860
             WHEN 061                                                   00008870
               MOVE 252 TO WS-MIN                                       00008880
               MOVE 38560 TO WS-MAX                                     00008890
               MOVE 0.0108 TO WS-RATE                                   00008900
               IF VP-STATE NOT = 'A'                                    00008910
                   MOVE 'VP0002' TO VP-RESULT                           00008920
               ELSE IF VP-CHANNEL NOT = 'T'                             00008930
                   MOVE 'VP0003' TO VP-RESULT                           00008940
               ELSE IF VP-AMOUNT < WS-MIN                               00008950
                    OR VP-AMOUNT > WS-MAX                               00008960
                   MOVE 'VP0004' TO VP-RESULT                           00008970
               ELSE                                                     00008980
                   MOVE WS-RATE TO VP-RATE                              00008990
               END-IF END-IF END-IF                                     00009000
             WHEN 062                                                   00009010
               MOVE 259 TO WS-MIN                                       00009020
               MOVE 38604 TO WS-MAX                                     00009030
               MOVE 0.0119 TO WS-RATE                                   00009040
               IF VP-STATE NOT = 'A'                                    00009050
                   MOVE 'VP0002' TO VP-RESULT                           00009060
               ELSE IF VP-CHANNEL NOT = 'D'                             00009070
                   MOVE 'VP0003' TO VP-RESULT                           00009080
               ELSE IF VP-AMOUNT < WS-MIN                               00009090
                    OR VP-AMOUNT > WS-MAX                               00009100
                   MOVE 'VP0004' TO VP-RESULT                           00009110
               ELSE                                                     00009120
                   MOVE WS-RATE TO VP-RATE                              00009130
               END-IF END-IF END-IF                                     00009140
             WHEN 063                                                   00009150
               MOVE 266 TO WS-MIN                                       00009160
               MOVE 38648 TO WS-MAX                                     00009170
               MOVE 0.0130 TO WS-RATE                                   00009180
               IF VP-STATE NOT = 'A'                                    00009190
                   MOVE 'VP0002' TO VP-RESULT                           00009200
               ELSE IF VP-CHANNEL NOT = 'S'                             00009210
                   MOVE 'VP0003' TO VP-RESULT                           00009220
               ELSE IF VP-AMOUNT < WS-MIN                               00009230
                    OR VP-AMOUNT > WS-MAX                               00009240
                   MOVE 'VP0004' TO VP-RESULT                           00009250
               ELSE                                                     00009260
                   MOVE WS-RATE TO VP-RATE                              00009270
               END-IF END-IF END-IF                                     00009280
             WHEN 064                                                   00009290
               MOVE 273 TO WS-MIN                                       00009300
               MOVE 38692 TO WS-MAX                                     00009310
               MOVE 0.0141 TO WS-RATE                                   00009320
               IF VP-STATE NOT = 'A'                                    00009330
                   MOVE 'VP0002' TO VP-RESULT                           00009340
               ELSE IF VP-CHANNEL NOT = 'T'                             00009350
                   MOVE 'VP0003' TO VP-RESULT                           00009360
               ELSE IF VP-AMOUNT < WS-MIN                               00009370
                    OR VP-AMOUNT > WS-MAX                               00009380
                   MOVE 'VP0004' TO VP-RESULT                           00009390
               ELSE                                                     00009400
                   MOVE WS-RATE TO VP-RATE                              00009410
               END-IF END-IF END-IF                                     00009420
             WHEN 065                                                   00009430
               MOVE 280 TO WS-MIN                                       00009440
               MOVE 38736 TO WS-MAX                                     00009450
               MOVE 0.0152 TO WS-RATE                                   00009460
               IF VP-STATE NOT = 'A'                                    00009470
                   MOVE 'VP0002' TO VP-RESULT                           00009480
               ELSE IF VP-CHANNEL NOT = 'D'                             00009490
                   MOVE 'VP0003' TO VP-RESULT                           00009500
               ELSE IF VP-AMOUNT < WS-MIN                               00009510
                    OR VP-AMOUNT > WS-MAX                               00009520
                   MOVE 'VP0004' TO VP-RESULT                           00009530
               ELSE                                                     00009540
                   MOVE WS-RATE TO VP-RATE                              00009550
               END-IF END-IF END-IF                                     00009560
             WHEN 066                                                   00009570
               MOVE 287 TO WS-MIN                                       00009580
               MOVE 38780 TO WS-MAX                                     00009590
               MOVE 0.0163 TO WS-RATE                                   00009600
               IF VP-STATE NOT = 'A'                                    00009610
                   MOVE 'VP0002' TO VP-RESULT                           00009620
               ELSE IF VP-CHANNEL NOT = 'S'                             00009630
                   MOVE 'VP0003' TO VP-RESULT                           00009640
               ELSE IF VP-AMOUNT < WS-MIN                               00009650
                    OR VP-AMOUNT > WS-MAX                               00009660
                   MOVE 'VP0004' TO VP-RESULT                           00009670
               ELSE                                                     00009680
                   MOVE WS-RATE TO VP-RATE                              00009690
               END-IF END-IF END-IF                                     00009700
             WHEN 067                                                   00009710
               MOVE 294 TO WS-MIN                                       00009720
               MOVE 38824 TO WS-MAX                                     00009730
               MOVE 0.0174 TO WS-RATE                                   00009740
               IF VP-STATE NOT = 'A'                                    00009750
                   MOVE 'VP0002' TO VP-RESULT                           00009760
               ELSE IF VP-CHANNEL NOT = 'T'                             00009770
                   MOVE 'VP0003' TO VP-RESULT                           00009780
               ELSE IF VP-AMOUNT < WS-MIN                               00009790
                    OR VP-AMOUNT > WS-MAX                               00009800
                   MOVE 'VP0004' TO VP-RESULT                           00009810
               ELSE                                                     00009820
                   MOVE WS-RATE TO VP-RATE                              00009830
               END-IF END-IF END-IF                                     00009840
             WHEN 068                                                   00009850
               MOVE 301 TO WS-MIN                                       00009860
               MOVE 38868 TO WS-MAX                                     00009870
               MOVE 0.0185 TO WS-RATE                                   00009880
               IF VP-STATE NOT = 'A'                                    00009890
                   MOVE 'VP0002' TO VP-RESULT                           00009900
               ELSE IF VP-CHANNEL NOT = 'D'                             00009910
                   MOVE 'VP0003' TO VP-RESULT                           00009920
               ELSE IF VP-AMOUNT < WS-MIN                               00009930
                    OR VP-AMOUNT > WS-MAX                               00009940
                   MOVE 'VP0004' TO VP-RESULT                           00009950
               ELSE                                                     00009960
                   MOVE WS-RATE TO VP-RATE                              00009970
               END-IF END-IF END-IF                                     00009980
             WHEN 069                                                   00009990
               MOVE 308 TO WS-MIN                                       00010000
               MOVE 38912 TO WS-MAX                                     00010010
               MOVE 0.0196 TO WS-RATE                                   00010020
               IF VP-STATE NOT = 'A'                                    00010030
                   MOVE 'VP0002' TO VP-RESULT                           00010040
               ELSE IF VP-CHANNEL NOT = 'S'                             00010050
                   MOVE 'VP0003' TO VP-RESULT                           00010060
               ELSE IF VP-AMOUNT < WS-MIN                               00010070
                    OR VP-AMOUNT > WS-MAX                               00010080
                   MOVE 'VP0004' TO VP-RESULT                           00010090
               ELSE                                                     00010100
                   MOVE WS-RATE TO VP-RATE                              00010110
               END-IF END-IF END-IF                                     00010120
             WHEN 070                                                   00010130
               MOVE 315 TO WS-MIN                                       00010140
               MOVE 38956 TO WS-MAX                                     00010150
               MOVE 0.0207 TO WS-RATE                                   00010160
               IF VP-STATE NOT = 'A'                                    00010170
                   MOVE 'VP0002' TO VP-RESULT                           00010180
               ELSE IF VP-CHANNEL NOT = 'T'                             00010190
                   MOVE 'VP0003' TO VP-RESULT                           00010200
               ELSE IF VP-AMOUNT < WS-MIN                               00010210
                    OR VP-AMOUNT > WS-MAX                               00010220
                   MOVE 'VP0004' TO VP-RESULT                           00010230
               ELSE                                                     00010240
                   MOVE WS-RATE TO VP-RATE                              00010250
               END-IF END-IF END-IF                                     00010260
             WHEN 071                                                   00010270
               MOVE 322 TO WS-MIN                                       00010280
               MOVE 39000 TO WS-MAX                                     00010290
               MOVE 0.0218 TO WS-RATE                                   00010300
               IF VP-STATE NOT = 'A'                                    00010310
                   MOVE 'VP0002' TO VP-RESULT                           00010320
               ELSE IF VP-CHANNEL NOT = 'D'                             00010330
                   MOVE 'VP0003' TO VP-RESULT                           00010340
               ELSE IF VP-AMOUNT < WS-MIN                               00010350
                    OR VP-AMOUNT > WS-MAX                               00010360
                   MOVE 'VP0004' TO VP-RESULT                           00010370
               ELSE                                                     00010380
                   MOVE WS-RATE TO VP-RATE                              00010390
               END-IF END-IF END-IF                                     00010400
             WHEN 072                                                   00010410
               MOVE 329 TO WS-MIN                                       00010420
               MOVE 39044 TO WS-MAX                                     00010430
               MOVE 0.0229 TO WS-RATE                                   00010440
               IF VP-STATE NOT = 'A'                                    00010450
                   MOVE 'VP0002' TO VP-RESULT                           00010460
               ELSE IF VP-CHANNEL NOT = 'S'                             00010470
                   MOVE 'VP0003' TO VP-RESULT                           00010480
               ELSE IF VP-AMOUNT < WS-MIN                               00010490
                    OR VP-AMOUNT > WS-MAX                               00010500
                   MOVE 'VP0004' TO VP-RESULT                           00010510
               ELSE                                                     00010520
                   MOVE WS-RATE TO VP-RATE                              00010530
               END-IF END-IF END-IF                                     00010540
             WHEN 073                                                   00010550
               MOVE 336 TO WS-MIN                                       00010560
               MOVE 39088 TO WS-MAX                                     00010570
               MOVE 0.0240 TO WS-RATE                                   00010580
               IF VP-STATE NOT = 'A'                                    00010590
                   MOVE 'VP0002' TO VP-RESULT                           00010600
               ELSE IF VP-CHANNEL NOT = 'T'                             00010610
                   MOVE 'VP0003' TO VP-RESULT                           00010620
               ELSE IF VP-AMOUNT < WS-MIN                               00010630
                    OR VP-AMOUNT > WS-MAX                               00010640
                   MOVE 'VP0004' TO VP-RESULT                           00010650
               ELSE                                                     00010660
                   MOVE WS-RATE TO VP-RATE                              00010670
               END-IF END-IF END-IF                                     00010680
             WHEN 074                                                   00010690
               MOVE 343 TO WS-MIN                                       00010700
               MOVE 39132 TO WS-MAX                                     00010710
               MOVE 0.0251 TO WS-RATE                                   00010720
               IF VP-STATE NOT = 'A'                                    00010730
                   MOVE 'VP0002' TO VP-RESULT                           00010740
               ELSE IF VP-CHANNEL NOT = 'D'                             00010750
                   MOVE 'VP0003' TO VP-RESULT                           00010760
               ELSE IF VP-AMOUNT < WS-MIN                               00010770
                    OR VP-AMOUNT > WS-MAX                               00010780
                   MOVE 'VP0004' TO VP-RESULT                           00010790
               ELSE                                                     00010800
                   MOVE WS-RATE TO VP-RATE                              00010810
               END-IF END-IF END-IF                                     00010820
             WHEN 075                                                   00010830
               MOVE 350 TO WS-MIN                                       00010840
               MOVE 39176 TO WS-MAX                                     00010850
               MOVE 0.0262 TO WS-RATE                                   00010860
               IF VP-STATE NOT = 'A'                                    00010870
                   MOVE 'VP0002' TO VP-RESULT                           00010880
               ELSE IF VP-CHANNEL NOT = 'S'                             00010890
                   MOVE 'VP0003' TO VP-RESULT                           00010900
               ELSE IF VP-AMOUNT < WS-MIN                               00010910
                    OR VP-AMOUNT > WS-MAX                               00010920
                   MOVE 'VP0004' TO VP-RESULT                           00010930
               ELSE                                                     00010940
                   MOVE WS-RATE TO VP-RATE                              00010950
               END-IF END-IF END-IF                                     00010960
             WHEN 076                                                   00010970
               MOVE 357 TO WS-MIN                                       00010980
               MOVE 39220 TO WS-MAX                                     00010990
               MOVE 0.0273 TO WS-RATE                                   00011000
               IF VP-STATE NOT = 'A'                                    00011010
                   MOVE 'VP0002' TO VP-RESULT                           00011020
               ELSE IF VP-CHANNEL NOT = 'T'                             00011030
                   MOVE 'VP0003' TO VP-RESULT                           00011040
               ELSE IF VP-AMOUNT < WS-MIN                               00011050
                    OR VP-AMOUNT > WS-MAX                               00011060
                   MOVE 'VP0004' TO VP-RESULT                           00011070
               ELSE                                                     00011080
                   MOVE WS-RATE TO VP-RATE                              00011090
               END-IF END-IF END-IF                                     00011100
             WHEN 077                                                   00011110
               MOVE 364 TO WS-MIN                                       00011120
               MOVE 39264 TO WS-MAX                                     00011130
               MOVE 0.0284 TO WS-RATE                                   00011140
               IF VP-STATE NOT = 'A'                                    00011150
                   MOVE 'VP0002' TO VP-RESULT                           00011160
               ELSE IF VP-CHANNEL NOT = 'D'                             00011170
                   MOVE 'VP0003' TO VP-RESULT                           00011180
               ELSE IF VP-AMOUNT < WS-MIN                               00011190
                    OR VP-AMOUNT > WS-MAX                               00011200
                   MOVE 'VP0004' TO VP-RESULT                           00011210
               ELSE                                                     00011220
                   MOVE WS-RATE TO VP-RATE                              00011230
               END-IF END-IF END-IF                                     00011240
             WHEN 078                                                   00011250
               MOVE 371 TO WS-MIN                                       00011260
               MOVE 39308 TO WS-MAX                                     00011270
               MOVE 0.0295 TO WS-RATE                                   00011280
               IF VP-STATE NOT = 'A'                                    00011290
                   MOVE 'VP0002' TO VP-RESULT                           00011300
               ELSE IF VP-CHANNEL NOT = 'S'                             00011310
                   MOVE 'VP0003' TO VP-RESULT                           00011320
               ELSE IF VP-AMOUNT < WS-MIN                               00011330
                    OR VP-AMOUNT > WS-MAX                               00011340
                   MOVE 'VP0004' TO VP-RESULT                           00011350
               ELSE                                                     00011360
                   MOVE WS-RATE TO VP-RATE                              00011370
               END-IF END-IF END-IF                                     00011380
             WHEN 079                                                   00011390
               MOVE 378 TO WS-MIN                                       00011400
               MOVE 39352 TO WS-MAX                                     00011410
               MOVE 0.0306 TO WS-RATE                                   00011420
               IF VP-STATE NOT = 'A'                                    00011430
                   MOVE 'VP0002' TO VP-RESULT                           00011440
               ELSE IF VP-CHANNEL NOT = 'T'                             00011450
                   MOVE 'VP0003' TO VP-RESULT                           00011460
               ELSE IF VP-AMOUNT < WS-MIN                               00011470
                    OR VP-AMOUNT > WS-MAX                               00011480
                   MOVE 'VP0004' TO VP-RESULT                           00011490
               ELSE                                                     00011500
                   MOVE WS-RATE TO VP-RATE                              00011510
               END-IF END-IF END-IF                                     00011520
             WHEN 080                                                   00011530
               MOVE 385 TO WS-MIN                                       00011540
               MOVE 39396 TO WS-MAX                                     00011550
               MOVE 0.0317 TO WS-RATE                                   00011560
               IF VP-STATE NOT = 'A'                                    00011570
                   MOVE 'VP0002' TO VP-RESULT                           00011580
               ELSE IF VP-CHANNEL NOT = 'D'                             00011590
                   MOVE 'VP0003' TO VP-RESULT                           00011600
               ELSE IF VP-AMOUNT < WS-MIN                               00011610
                    OR VP-AMOUNT > WS-MAX                               00011620
                   MOVE 'VP0004' TO VP-RESULT                           00011630
               ELSE                                                     00011640
                   MOVE WS-RATE TO VP-RATE                              00011650
               END-IF END-IF END-IF                                     00011660
             WHEN 081                                                   00011670
               MOVE 392 TO WS-MIN                                       00011680
               MOVE 39440 TO WS-MAX                                     00011690
               MOVE 0.0328 TO WS-RATE                                   00011700
               IF VP-STATE NOT = 'A'                                    00011710
                   MOVE 'VP0002' TO VP-RESULT                           00011720
               ELSE IF VP-CHANNEL NOT = 'S'                             00011730
                   MOVE 'VP0003' TO VP-RESULT                           00011740
               ELSE IF VP-AMOUNT < WS-MIN                               00011750
                    OR VP-AMOUNT > WS-MAX                               00011760
                   MOVE 'VP0004' TO VP-RESULT                           00011770
               ELSE                                                     00011780
                   MOVE WS-RATE TO VP-RATE                              00011790
               END-IF END-IF END-IF                                     00011800
             WHEN 082                                                   00011810
               MOVE 399 TO WS-MIN                                       00011820
               MOVE 39484 TO WS-MAX                                     00011830
               MOVE 0.0339 TO WS-RATE                                   00011840
               IF VP-STATE NOT = 'A'                                    00011850
                   MOVE 'VP0002' TO VP-RESULT                           00011860
               ELSE IF VP-CHANNEL NOT = 'T'                             00011870
                   MOVE 'VP0003' TO VP-RESULT                           00011880
               ELSE IF VP-AMOUNT < WS-MIN                               00011890
                    OR VP-AMOUNT > WS-MAX                               00011900
                   MOVE 'VP0004' TO VP-RESULT                           00011910
               ELSE                                                     00011920
                   MOVE WS-RATE TO VP-RATE                              00011930
               END-IF END-IF END-IF                                     00011940
             WHEN 083                                                   00011950
               MOVE 406 TO WS-MIN                                       00011960
               MOVE 39528 TO WS-MAX                                     00011970
               MOVE 0.0350 TO WS-RATE                                   00011980
               IF VP-STATE NOT = 'A'                                    00011990
                   MOVE 'VP0002' TO VP-RESULT                           00012000
               ELSE IF VP-CHANNEL NOT = 'D'                             00012010
                   MOVE 'VP0003' TO VP-RESULT                           00012020
               ELSE IF VP-AMOUNT < WS-MIN                               00012030
                    OR VP-AMOUNT > WS-MAX                               00012040
                   MOVE 'VP0004' TO VP-RESULT                           00012050
               ELSE                                                     00012060
                   MOVE WS-RATE TO VP-RATE                              00012070
               END-IF END-IF END-IF                                     00012080
             WHEN 084                                                   00012090
               MOVE 413 TO WS-MIN                                       00012100
               MOVE 39572 TO WS-MAX                                     00012110
               MOVE 0.0361 TO WS-RATE                                   00012120
               IF VP-STATE NOT = 'A'                                    00012130
                   MOVE 'VP0002' TO VP-RESULT                           00012140
               ELSE IF VP-CHANNEL NOT = 'S'                             00012150
                   MOVE 'VP0003' TO VP-RESULT                           00012160
               ELSE IF VP-AMOUNT < WS-MIN                               00012170
                    OR VP-AMOUNT > WS-MAX                               00012180
                   MOVE 'VP0004' TO VP-RESULT                           00012190
               ELSE                                                     00012200
                   MOVE WS-RATE TO VP-RATE                              00012210
               END-IF END-IF END-IF                                     00012220
             WHEN 085                                                   00012230
               MOVE 420 TO WS-MIN                                       00012240
               MOVE 39616 TO WS-MAX                                     00012250
               MOVE 0.0372 TO WS-RATE                                   00012260
               IF VP-STATE NOT = 'A'                                    00012270
                   MOVE 'VP0002' TO VP-RESULT                           00012280
               ELSE IF VP-CHANNEL NOT = 'T'                             00012290
                   MOVE 'VP0003' TO VP-RESULT                           00012300
               ELSE IF VP-AMOUNT < WS-MIN                               00012310
                    OR VP-AMOUNT > WS-MAX                               00012320
                   MOVE 'VP0004' TO VP-RESULT                           00012330
               ELSE                                                     00012340
                   MOVE WS-RATE TO VP-RATE                              00012350
               END-IF END-IF END-IF                                     00012360
             WHEN 086                                                   00012370
               MOVE 427 TO WS-MIN                                       00012380
               MOVE 39660 TO WS-MAX                                     00012390
               MOVE 0.0383 TO WS-RATE                                   00012400
               IF VP-STATE NOT = 'A'                                    00012410
                   MOVE 'VP0002' TO VP-RESULT                           00012420
               ELSE IF VP-CHANNEL NOT = 'D'                             00012430
                   MOVE 'VP0003' TO VP-RESULT                           00012440
               ELSE IF VP-AMOUNT < WS-MIN                               00012450
                    OR VP-AMOUNT > WS-MAX                               00012460
                   MOVE 'VP0004' TO VP-RESULT                           00012470
               ELSE                                                     00012480
                   MOVE WS-RATE TO VP-RATE                              00012490
               END-IF END-IF END-IF                                     00012500
             WHEN 087                                                   00012510
               MOVE 434 TO WS-MIN                                       00012520
               MOVE 39704 TO WS-MAX                                     00012530
               MOVE 0.0394 TO WS-RATE                                   00012540
               IF VP-STATE NOT = 'A'                                    00012550
                   MOVE 'VP0002' TO VP-RESULT                           00012560
               ELSE IF VP-CHANNEL NOT = 'S'                             00012570
                   MOVE 'VP0003' TO VP-RESULT                           00012580
               ELSE IF VP-AMOUNT < WS-MIN                               00012590
                    OR VP-AMOUNT > WS-MAX                               00012600
                   MOVE 'VP0004' TO VP-RESULT                           00012610
               ELSE                                                     00012620
                   MOVE WS-RATE TO VP-RATE                              00012630
               END-IF END-IF END-IF                                     00012640
             WHEN 088                                                   00012650
               MOVE 441 TO WS-MIN                                       00012660
               MOVE 39748 TO WS-MAX                                     00012670
               MOVE 0.0405 TO WS-RATE                                   00012680
               IF VP-STATE NOT = 'A'                                    00012690
                   MOVE 'VP0002' TO VP-RESULT                           00012700
               ELSE IF VP-CHANNEL NOT = 'T'                             00012710
                   MOVE 'VP0003' TO VP-RESULT                           00012720
               ELSE IF VP-AMOUNT < WS-MIN                               00012730
                    OR VP-AMOUNT > WS-MAX                               00012740
                   MOVE 'VP0004' TO VP-RESULT                           00012750
               ELSE                                                     00012760
                   MOVE WS-RATE TO VP-RATE                              00012770
               END-IF END-IF END-IF                                     00012780
             WHEN 089                                                   00012790
               MOVE 448 TO WS-MIN                                       00012800
               MOVE 39792 TO WS-MAX                                     00012810
               MOVE 0.0416 TO WS-RATE                                   00012820
               IF VP-STATE NOT = 'A'                                    00012830
                   MOVE 'VP0002' TO VP-RESULT                           00012840
               ELSE IF VP-CHANNEL NOT = 'D'                             00012850
                   MOVE 'VP0003' TO VP-RESULT                           00012860
               ELSE IF VP-AMOUNT < WS-MIN                               00012870
                    OR VP-AMOUNT > WS-MAX                               00012880
                   MOVE 'VP0004' TO VP-RESULT                           00012890
               ELSE                                                     00012900
                   MOVE WS-RATE TO VP-RATE                              00012910
               END-IF END-IF END-IF                                     00012920
             WHEN 090                                                   00012930
               MOVE 455 TO WS-MIN                                       00012940
               MOVE 39836 TO WS-MAX                                     00012950
               MOVE 0.0427 TO WS-RATE                                   00012960
               IF VP-STATE NOT = 'A'                                    00012970
                   MOVE 'VP0002' TO VP-RESULT                           00012980
               ELSE IF VP-CHANNEL NOT = 'S'                             00012990
                   MOVE 'VP0003' TO VP-RESULT                           00013000
               ELSE IF VP-AMOUNT < WS-MIN                               00013010
                    OR VP-AMOUNT > WS-MAX                               00013020
                   MOVE 'VP0004' TO VP-RESULT                           00013030
               ELSE                                                     00013040
                   MOVE WS-RATE TO VP-RATE                              00013050
               END-IF END-IF END-IF                                     00013060
             WHEN 091                                                   00013070
               MOVE 462 TO WS-MIN                                       00013080
               MOVE 39880 TO WS-MAX                                     00013090
               MOVE 0.0438 TO WS-RATE                                   00013100
               IF VP-STATE NOT = 'A'                                    00013110
                   MOVE 'VP0002' TO VP-RESULT                           00013120
               ELSE IF VP-CHANNEL NOT = 'T'                             00013130
                   MOVE 'VP0003' TO VP-RESULT                           00013140
               ELSE IF VP-AMOUNT < WS-MIN                               00013150
                    OR VP-AMOUNT > WS-MAX                               00013160
                   MOVE 'VP0004' TO VP-RESULT                           00013170
               ELSE                                                     00013180
                   MOVE WS-RATE TO VP-RATE                              00013190
               END-IF END-IF END-IF                                     00013200
             WHEN 092                                                   00013210
               MOVE 469 TO WS-MIN                                       00013220
               MOVE 39924 TO WS-MAX                                     00013230
               MOVE 0.0449 TO WS-RATE                                   00013240
               IF VP-STATE NOT = 'A'                                    00013250
                   MOVE 'VP0002' TO VP-RESULT                           00013260
               ELSE IF VP-CHANNEL NOT = 'D'                             00013270
                   MOVE 'VP0003' TO VP-RESULT                           00013280
               ELSE IF VP-AMOUNT < WS-MIN                               00013290
                    OR VP-AMOUNT > WS-MAX                               00013300
                   MOVE 'VP0004' TO VP-RESULT                           00013310
               ELSE                                                     00013320
                   MOVE WS-RATE TO VP-RATE                              00013330
               END-IF END-IF END-IF                                     00013340
             WHEN 093                                                   00013350
               MOVE 476 TO WS-MIN                                       00013360
               MOVE 39968 TO WS-MAX                                     00013370
               MOVE 0.0460 TO WS-RATE                                   00013380
               IF VP-STATE NOT = 'A'                                    00013390
                   MOVE 'VP0002' TO VP-RESULT                           00013400
               ELSE IF VP-CHANNEL NOT = 'S'                             00013410
                   MOVE 'VP0003' TO VP-RESULT                           00013420
               ELSE IF VP-AMOUNT < WS-MIN                               00013430
                    OR VP-AMOUNT > WS-MAX                               00013440
                   MOVE 'VP0004' TO VP-RESULT                           00013450
               ELSE                                                     00013460
                   MOVE WS-RATE TO VP-RATE                              00013470
               END-IF END-IF END-IF                                     00013480
             WHEN 094                                                   00013490
               MOVE 483 TO WS-MIN                                       00013500
               MOVE 40012 TO WS-MAX                                     00013510
               MOVE 0.0471 TO WS-RATE                                   00013520
               IF VP-STATE NOT = 'A'                                    00013530
                   MOVE 'VP0002' TO VP-RESULT                           00013540
               ELSE IF VP-CHANNEL NOT = 'T'                             00013550
                   MOVE 'VP0003' TO VP-RESULT                           00013560
               ELSE IF VP-AMOUNT < WS-MIN                               00013570
                    OR VP-AMOUNT > WS-MAX                               00013580
                   MOVE 'VP0004' TO VP-RESULT                           00013590
               ELSE                                                     00013600
                   MOVE WS-RATE TO VP-RATE                              00013610
               END-IF END-IF END-IF                                     00013620
             WHEN 095                                                   00013630
               MOVE 490 TO WS-MIN                                       00013640
               MOVE 40056 TO WS-MAX                                     00013650
               MOVE 0.0482 TO WS-RATE                                   00013660
               IF VP-STATE NOT = 'A'                                    00013670
                   MOVE 'VP0002' TO VP-RESULT                           00013680
               ELSE IF VP-CHANNEL NOT = 'D'                             00013690
                   MOVE 'VP0003' TO VP-RESULT                           00013700
               ELSE IF VP-AMOUNT < WS-MIN                               00013710
                    OR VP-AMOUNT > WS-MAX                               00013720
                   MOVE 'VP0004' TO VP-RESULT                           00013730
               ELSE                                                     00013740
                   MOVE WS-RATE TO VP-RATE                              00013750
               END-IF END-IF END-IF                                     00013760
             WHEN 096                                                   00013770
               MOVE 497 TO WS-MIN                                       00013780
               MOVE 40100 TO WS-MAX                                     00013790
               MOVE 0.0493 TO WS-RATE                                   00013800
               IF VP-STATE NOT = 'A'                                    00013810
                   MOVE 'VP0002' TO VP-RESULT                           00013820
               ELSE IF VP-CHANNEL NOT = 'S'                             00013830
                   MOVE 'VP0003' TO VP-RESULT                           00013840
               ELSE IF VP-AMOUNT < WS-MIN                               00013850
                    OR VP-AMOUNT > WS-MAX                               00013860
                   MOVE 'VP0004' TO VP-RESULT                           00013870
               ELSE                                                     00013880
                   MOVE WS-RATE TO VP-RATE                              00013890
               END-IF END-IF END-IF                                     00013900
             WHEN 097                                                   00013910
               MOVE 504 TO WS-MIN                                       00013920
               MOVE 40144 TO WS-MAX                                     00013930
               MOVE 0.0504 TO WS-RATE                                   00013940
               IF VP-STATE NOT = 'A'                                    00013950
                   MOVE 'VP0002' TO VP-RESULT                           00013960
               ELSE IF VP-CHANNEL NOT = 'T'                             00013970
                   MOVE 'VP0003' TO VP-RESULT                           00013980
               ELSE IF VP-AMOUNT < WS-MIN                               00013990
                    OR VP-AMOUNT > WS-MAX                               00014000
                   MOVE 'VP0004' TO VP-RESULT                           00014010
               ELSE                                                     00014020
                   MOVE WS-RATE TO VP-RATE                              00014030
               END-IF END-IF END-IF                                     00014040
             WHEN 098                                                   00014050
               MOVE 511 TO WS-MIN                                       00014060
               MOVE 40188 TO WS-MAX                                     00014070
               MOVE 0.0515 TO WS-RATE                                   00014080
               IF VP-STATE NOT = 'A'                                    00014090
                   MOVE 'VP0002' TO VP-RESULT                           00014100
               ELSE IF VP-CHANNEL NOT = 'D'                             00014110
                   MOVE 'VP0003' TO VP-RESULT                           00014120
               ELSE IF VP-AMOUNT < WS-MIN                               00014130
                    OR VP-AMOUNT > WS-MAX                               00014140
                   MOVE 'VP0004' TO VP-RESULT                           00014150
               ELSE                                                     00014160
                   MOVE WS-RATE TO VP-RATE                              00014170
               END-IF END-IF END-IF                                     00014180
             WHEN 099                                                   00014190
               MOVE 518 TO WS-MIN                                       00014200
               MOVE 40232 TO WS-MAX                                     00014210
               MOVE 0.0526 TO WS-RATE                                   00014220
               IF VP-STATE NOT = 'A'                                    00014230
                   MOVE 'VP0002' TO VP-RESULT                           00014240
               ELSE IF VP-CHANNEL NOT = 'S'                             00014250
                   MOVE 'VP0003' TO VP-RESULT                           00014260
               ELSE IF VP-AMOUNT < WS-MIN                               00014270
                    OR VP-AMOUNT > WS-MAX                               00014280
                   MOVE 'VP0004' TO VP-RESULT                           00014290
               ELSE                                                     00014300
                   MOVE WS-RATE TO VP-RATE                              00014310
               END-IF END-IF END-IF                                     00014320
             WHEN 100                                                   00014330
               MOVE 525 TO WS-MIN                                       00014340
               MOVE 40276 TO WS-MAX                                     00014350
               MOVE 0.0537 TO WS-RATE                                   00014360
               IF VP-STATE NOT = 'A'                                    00014370
                   MOVE 'VP0002' TO VP-RESULT                           00014380
               ELSE IF VP-CHANNEL NOT = 'T'                             00014390
                   MOVE 'VP0003' TO VP-RESULT                           00014400
               ELSE IF VP-AMOUNT < WS-MIN                               00014410
                    OR VP-AMOUNT > WS-MAX                               00014420
                   MOVE 'VP0004' TO VP-RESULT                           00014430
               ELSE                                                     00014440
                   MOVE WS-RATE TO VP-RATE                              00014450
               END-IF END-IF END-IF                                     00014460
             WHEN 101                                                   00014470
               MOVE 532 TO WS-MIN                                       00014480
               MOVE 40320 TO WS-MAX                                     00014490
               MOVE 0.0548 TO WS-RATE                                   00014500
               IF VP-STATE NOT = 'A'                                    00014510
                   MOVE 'VP0002' TO VP-RESULT                           00014520
               ELSE IF VP-CHANNEL NOT = 'D'                             00014530
                   MOVE 'VP0003' TO VP-RESULT                           00014540
               ELSE IF VP-AMOUNT < WS-MIN                               00014550
                    OR VP-AMOUNT > WS-MAX                               00014560
                   MOVE 'VP0004' TO VP-RESULT                           00014570
               ELSE                                                     00014580
                   MOVE WS-RATE TO VP-RATE                              00014590
               END-IF END-IF END-IF                                     00014600
             WHEN 102                                                   00014610
               MOVE 539 TO WS-MIN                                       00014620
               MOVE 40364 TO WS-MAX                                     00014630
               MOVE 0.0559 TO WS-RATE                                   00014640
               IF VP-STATE NOT = 'A'                                    00014650
                   MOVE 'VP0002' TO VP-RESULT                           00014660
               ELSE IF VP-CHANNEL NOT = 'S'                             00014670
                   MOVE 'VP0003' TO VP-RESULT                           00014680
               ELSE IF VP-AMOUNT < WS-MIN                               00014690
                    OR VP-AMOUNT > WS-MAX                               00014700
                   MOVE 'VP0004' TO VP-RESULT                           00014710
               ELSE                                                     00014720
                   MOVE WS-RATE TO VP-RATE                              00014730
               END-IF END-IF END-IF                                     00014740
             WHEN 103                                                   00014750
               MOVE 546 TO WS-MIN                                       00014760
               MOVE 40408 TO WS-MAX                                     00014770
               MOVE 0.0570 TO WS-RATE                                   00014780
               IF VP-STATE NOT = 'A'                                    00014790
                   MOVE 'VP0002' TO VP-RESULT                           00014800
               ELSE IF VP-CHANNEL NOT = 'T'                             00014810
                   MOVE 'VP0003' TO VP-RESULT                           00014820
               ELSE IF VP-AMOUNT < WS-MIN                               00014830
                    OR VP-AMOUNT > WS-MAX                               00014840
                   MOVE 'VP0004' TO VP-RESULT                           00014850
               ELSE                                                     00014860
                   MOVE WS-RATE TO VP-RATE                              00014870
               END-IF END-IF END-IF                                     00014880
             WHEN 104                                                   00014890
               MOVE 553 TO WS-MIN                                       00014900
               MOVE 40452 TO WS-MAX                                     00014910
               MOVE 0.0581 TO WS-RATE                                   00014920
               IF VP-STATE NOT = 'A'                                    00014930
                   MOVE 'VP0002' TO VP-RESULT                           00014940
               ELSE IF VP-CHANNEL NOT = 'D'                             00014950
                   MOVE 'VP0003' TO VP-RESULT                           00014960
               ELSE IF VP-AMOUNT < WS-MIN                               00014970
                    OR VP-AMOUNT > WS-MAX                               00014980
                   MOVE 'VP0004' TO VP-RESULT                           00014990
               ELSE                                                     00015000
                   MOVE WS-RATE TO VP-RATE                              00015010
               END-IF END-IF END-IF                                     00015020
             WHEN 105                                                   00015030
               MOVE 560 TO WS-MIN                                       00015040
               MOVE 40496 TO WS-MAX                                     00015050
               MOVE 0.0592 TO WS-RATE                                   00015060
               IF VP-STATE NOT = 'A'                                    00015070
                   MOVE 'VP0002' TO VP-RESULT                           00015080
               ELSE IF VP-CHANNEL NOT = 'S'                             00015090
                   MOVE 'VP0003' TO VP-RESULT                           00015100
               ELSE IF VP-AMOUNT < WS-MIN                               00015110
                    OR VP-AMOUNT > WS-MAX                               00015120
                   MOVE 'VP0004' TO VP-RESULT                           00015130
               ELSE                                                     00015140
                   MOVE WS-RATE TO VP-RATE                              00015150
               END-IF END-IF END-IF                                     00015160
             WHEN OTHER                                                 00015170
               MOVE 'VP0006' TO VP-RESULT                               00015180
           END-EVALUATE.                                                00015190
       2000-PARAMETRO.                                                  00015200
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE                       00015210
             INTO :WS-MIN, :WS-MAX, :WS-RATE                            00015220
             FROM SYNTH.AI_POLICY                                       00015230
             WHERE POLICY_ID = :VP-POLICY                               00015240
               AND SEGMENT = :VP-SEGMENT                                00015250
           END-EXEC                                                     00015260
           EVALUATE SQLCODE                                             00015270
             WHEN ZERO                                                  00015280
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX              00015290
                   MOVE 'VP0004' TO VP-RESULT                           00015300
               ELSE MOVE WS-RATE TO VP-RATE END-IF                      00015310
             WHEN 100                                                   00015320
               MOVE 'VP0006' TO VP-RESULT                               00015330
             WHEN OTHER                                                 00015340
               MOVE 'VP0007' TO VP-RESULT                               00015350
           END-EVALUATE.                                                00015360
