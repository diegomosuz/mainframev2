       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BE7C2216.                                            00000020
      *ALTAMIRA LAB - MATRIZ SINTETICA DE CUSTODIA                      00000030
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA                       00000040
      *COBOL OBJETIVO 4.2                                               00000050
      *2026-12-14 ALTA MATRIZ PARAMETRICA                               00000060
       ENVIRONMENT DIVISION.                                            00000070
       DATA DIVISION.                                                   00000080
       WORKING-STORAGE SECTION.                                         00000090
       01 WS-RESP PIC S9(9) COMP.                                       00000100
       01 WS-LENGTH PIC S9(4) COMP.                                     00000110
       COPY BENC2216.                                                   00000120
       01 WS-PGM PIC X(8).                                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0100.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO VP-RESULT                                   00000180
           MOVE ZERO TO VP-RATE                                         00000190
           IF VP-POLICY = SPACES                                        00000200
               MOVE 'BE002216' TO VP-POLICY                             00000210
           END-IF                                                       00000220
           IF VP-AMOUNT < ZERO                                          00000230
               MOVE 'VP0001' TO VP-RESULT                               00000240
               GOBACK                                                   00000250
           END-IF                                                       00000260
           PERFORM 1000-DECISION                                        00000270
           IF VP-RESULT NOT = '000000' GOBACK END-IF                    00000280
           GOBACK.                                                      00000290
       1000-DECISION.                                                   00000300
           EVALUATE VP-SEGMENT                                          00000310
             WHEN 001                                                   00000320
               MOVE 808 TO WS-MIN                                       00000330
               MOVE 39480 TO WS-MAX                                     00000340
               MOVE 0.0512 TO WS-RATE                                   00000350
               IF VP-STATE NOT = 'A'                                    00000360
                   MOVE 'VP0002' TO VP-RESULT                           00000370
               ELSE IF VP-CHANNEL NOT = 'S'                             00000380
                   MOVE 'VP0003' TO VP-RESULT                           00000390
               ELSE IF VP-AMOUNT < WS-MIN                               00000400
                    OR VP-AMOUNT > WS-MAX                               00000410
                   MOVE 'VP0004' TO VP-RESULT                           00000420
               ELSE                                                     00000430
                   MOVE WS-RATE TO VP-RATE                              00000440
               END-IF END-IF END-IF                                     00000450
             WHEN 002                                                   00000460
               MOVE 815 TO WS-MIN                                       00000470
               MOVE 39524 TO WS-MAX                                     00000480
               MOVE 0.0523 TO WS-RATE                                   00000490
               IF VP-STATE NOT = 'A'                                    00000500
                   MOVE 'VP0002' TO VP-RESULT                           00000510
               ELSE IF VP-CHANNEL NOT = 'T'                             00000520
                   MOVE 'VP0003' TO VP-RESULT                           00000530
               ELSE IF VP-AMOUNT < WS-MIN                               00000540
                    OR VP-AMOUNT > WS-MAX                               00000550
                   MOVE 'VP0004' TO VP-RESULT                           00000560
               ELSE                                                     00000570
                   MOVE WS-RATE TO VP-RATE                              00000580
               END-IF END-IF END-IF                                     00000590
             WHEN 003                                                   00000600
               MOVE 822 TO WS-MIN                                       00000610
               MOVE 39568 TO WS-MAX                                     00000620
               MOVE 0.0534 TO WS-RATE                                   00000630
               IF VP-STATE NOT = 'A'                                    00000640
                   MOVE 'VP0002' TO VP-RESULT                           00000650
               ELSE IF VP-CHANNEL NOT = 'D'                             00000660
                   MOVE 'VP0003' TO VP-RESULT                           00000670
               ELSE IF VP-AMOUNT < WS-MIN                               00000680
                    OR VP-AMOUNT > WS-MAX                               00000690
                   MOVE 'VP0004' TO VP-RESULT                           00000700
               ELSE                                                     00000710
                   MOVE WS-RATE TO VP-RATE                              00000720
               END-IF END-IF END-IF                                     00000730
             WHEN 004                                                   00000740
               MOVE 829 TO WS-MIN                                       00000750
               MOVE 39612 TO WS-MAX                                     00000760
               MOVE 0.0545 TO WS-RATE                                   00000770
               IF VP-STATE NOT = 'A'                                    00000780
                   MOVE 'VP0002' TO VP-RESULT                           00000790
               ELSE IF VP-CHANNEL NOT = 'S'                             00000800
                   MOVE 'VP0003' TO VP-RESULT                           00000810
               ELSE IF VP-AMOUNT < WS-MIN                               00000820
                    OR VP-AMOUNT > WS-MAX                               00000830
                   MOVE 'VP0004' TO VP-RESULT                           00000840
               ELSE                                                     00000850
                   MOVE WS-RATE TO VP-RATE                              00000860
               END-IF END-IF END-IF                                     00000870
             WHEN 005                                                   00000880
               MOVE 836 TO WS-MIN                                       00000890
               MOVE 39656 TO WS-MAX                                     00000900
               MOVE 0.0556 TO WS-RATE                                   00000910
               IF VP-STATE NOT = 'A'                                    00000920
                   MOVE 'VP0002' TO VP-RESULT                           00000930
               ELSE IF VP-CHANNEL NOT = 'T'                             00000940
                   MOVE 'VP0003' TO VP-RESULT                           00000950
               ELSE IF VP-AMOUNT < WS-MIN                               00000960
                    OR VP-AMOUNT > WS-MAX                               00000970
                   MOVE 'VP0004' TO VP-RESULT                           00000980
               ELSE                                                     00000990
                   MOVE WS-RATE TO VP-RATE                              00001000
               END-IF END-IF END-IF                                     00001010
             WHEN 006                                                   00001020
               MOVE 843 TO WS-MIN                                       00001030
               MOVE 39700 TO WS-MAX                                     00001040
               MOVE 0.0567 TO WS-RATE                                   00001050
               IF VP-STATE NOT = 'A'                                    00001060
                   MOVE 'VP0002' TO VP-RESULT                           00001070
               ELSE IF VP-CHANNEL NOT = 'D'                             00001080
                   MOVE 'VP0003' TO VP-RESULT                           00001090
               ELSE IF VP-AMOUNT < WS-MIN                               00001100
                    OR VP-AMOUNT > WS-MAX                               00001110
                   MOVE 'VP0004' TO VP-RESULT                           00001120
               ELSE                                                     00001130
                   MOVE WS-RATE TO VP-RATE                              00001140
               END-IF END-IF END-IF                                     00001150
             WHEN 007                                                   00001160
               MOVE 850 TO WS-MIN                                       00001170
               MOVE 39744 TO WS-MAX                                     00001180
               MOVE 0.0578 TO WS-RATE                                   00001190
               IF VP-STATE NOT = 'A'                                    00001200
                   MOVE 'VP0002' TO VP-RESULT                           00001210
               ELSE IF VP-CHANNEL NOT = 'S'                             00001220
                   MOVE 'VP0003' TO VP-RESULT                           00001230
               ELSE IF VP-AMOUNT < WS-MIN                               00001240
                    OR VP-AMOUNT > WS-MAX                               00001250
                   MOVE 'VP0004' TO VP-RESULT                           00001260
               ELSE                                                     00001270
                   MOVE WS-RATE TO VP-RATE                              00001280
               END-IF END-IF END-IF                                     00001290
             WHEN 008                                                   00001300
               MOVE 857 TO WS-MIN                                       00001310
               MOVE 39788 TO WS-MAX                                     00001320
               MOVE 0.0589 TO WS-RATE                                   00001330
               IF VP-STATE NOT = 'A'                                    00001340
                   MOVE 'VP0002' TO VP-RESULT                           00001350
               ELSE IF VP-CHANNEL NOT = 'T'                             00001360
                   MOVE 'VP0003' TO VP-RESULT                           00001370
               ELSE IF VP-AMOUNT < WS-MIN                               00001380
                    OR VP-AMOUNT > WS-MAX                               00001390
                   MOVE 'VP0004' TO VP-RESULT                           00001400
               ELSE                                                     00001410
                   MOVE WS-RATE TO VP-RATE                              00001420
               END-IF END-IF END-IF                                     00001430
             WHEN 009                                                   00001440
               MOVE 864 TO WS-MIN                                       00001450
               MOVE 39832 TO WS-MAX                                     00001460
               MOVE 0.0600 TO WS-RATE                                   00001470
               IF VP-STATE NOT = 'A'                                    00001480
                   MOVE 'VP0002' TO VP-RESULT                           00001490
               ELSE IF VP-CHANNEL NOT = 'D'                             00001500
                   MOVE 'VP0003' TO VP-RESULT                           00001510
               ELSE IF VP-AMOUNT < WS-MIN                               00001520
                    OR VP-AMOUNT > WS-MAX                               00001530
                   MOVE 'VP0004' TO VP-RESULT                           00001540
               ELSE                                                     00001550
                   MOVE WS-RATE TO VP-RATE                              00001560
               END-IF END-IF END-IF                                     00001570
             WHEN 010                                                   00001580
               MOVE 871 TO WS-MIN                                       00001590
               MOVE 39876 TO WS-MAX                                     00001600
               MOVE 0.0611 TO WS-RATE                                   00001610
               IF VP-STATE NOT = 'A'                                    00001620
                   MOVE 'VP0002' TO VP-RESULT                           00001630
               ELSE IF VP-CHANNEL NOT = 'S'                             00001640
                   MOVE 'VP0003' TO VP-RESULT                           00001650
               ELSE IF VP-AMOUNT < WS-MIN                               00001660
                    OR VP-AMOUNT > WS-MAX                               00001670
                   MOVE 'VP0004' TO VP-RESULT                           00001680
               ELSE                                                     00001690
                   MOVE WS-RATE TO VP-RATE                              00001700
               END-IF END-IF END-IF                                     00001710
             WHEN 011                                                   00001720
               MOVE 878 TO WS-MIN                                       00001730
               MOVE 39920 TO WS-MAX                                     00001740
               MOVE 0.0622 TO WS-RATE                                   00001750
               IF VP-STATE NOT = 'A'                                    00001760
                   MOVE 'VP0002' TO VP-RESULT                           00001770
               ELSE IF VP-CHANNEL NOT = 'T'                             00001780
                   MOVE 'VP0003' TO VP-RESULT                           00001790
               ELSE IF VP-AMOUNT < WS-MIN                               00001800
                    OR VP-AMOUNT > WS-MAX                               00001810
                   MOVE 'VP0004' TO VP-RESULT                           00001820
               ELSE                                                     00001830
                   MOVE WS-RATE TO VP-RATE                              00001840
               END-IF END-IF END-IF                                     00001850
             WHEN 012                                                   00001860
               MOVE 885 TO WS-MIN                                       00001870
               MOVE 39964 TO WS-MAX                                     00001880
               MOVE 0.0633 TO WS-RATE                                   00001890
               IF VP-STATE NOT = 'A'                                    00001900
                   MOVE 'VP0002' TO VP-RESULT                           00001910
               ELSE IF VP-CHANNEL NOT = 'D'                             00001920
                   MOVE 'VP0003' TO VP-RESULT                           00001930
               ELSE IF VP-AMOUNT < WS-MIN                               00001940
                    OR VP-AMOUNT > WS-MAX                               00001950
                   MOVE 'VP0004' TO VP-RESULT                           00001960
               ELSE                                                     00001970
                   MOVE WS-RATE TO VP-RATE                              00001980
               END-IF END-IF END-IF                                     00001990
             WHEN 013                                                   00002000
               MOVE 892 TO WS-MIN                                       00002010
               MOVE 40008 TO WS-MAX                                     00002020
               MOVE 0.0644 TO WS-RATE                                   00002030
               IF VP-STATE NOT = 'A'                                    00002040
                   MOVE 'VP0002' TO VP-RESULT                           00002050
               ELSE IF VP-CHANNEL NOT = 'S'                             00002060
                   MOVE 'VP0003' TO VP-RESULT                           00002070
               ELSE IF VP-AMOUNT < WS-MIN                               00002080
                    OR VP-AMOUNT > WS-MAX                               00002090
                   MOVE 'VP0004' TO VP-RESULT                           00002100
               ELSE                                                     00002110
                   MOVE WS-RATE TO VP-RATE                              00002120
               END-IF END-IF END-IF                                     00002130
             WHEN 014                                                   00002140
               MOVE 899 TO WS-MIN                                       00002150
               MOVE 40052 TO WS-MAX                                     00002160
               MOVE 0.0655 TO WS-RATE                                   00002170
               IF VP-STATE NOT = 'A'                                    00002180
                   MOVE 'VP0002' TO VP-RESULT                           00002190
               ELSE IF VP-CHANNEL NOT = 'T'                             00002200
                   MOVE 'VP0003' TO VP-RESULT                           00002210
               ELSE IF VP-AMOUNT < WS-MIN                               00002220
                    OR VP-AMOUNT > WS-MAX                               00002230
                   MOVE 'VP0004' TO VP-RESULT                           00002240
               ELSE                                                     00002250
                   MOVE WS-RATE TO VP-RATE                              00002260
               END-IF END-IF END-IF                                     00002270
             WHEN 015                                                   00002280
               MOVE 906 TO WS-MIN                                       00002290
               MOVE 40096 TO WS-MAX                                     00002300
               MOVE 0.0666 TO WS-RATE                                   00002310
               IF VP-STATE NOT = 'A'                                    00002320
                   MOVE 'VP0002' TO VP-RESULT                           00002330
               ELSE IF VP-CHANNEL NOT = 'D'                             00002340
                   MOVE 'VP0003' TO VP-RESULT                           00002350
               ELSE IF VP-AMOUNT < WS-MIN                               00002360
                    OR VP-AMOUNT > WS-MAX                               00002370
                   MOVE 'VP0004' TO VP-RESULT                           00002380
               ELSE                                                     00002390
                   MOVE WS-RATE TO VP-RATE                              00002400
               END-IF END-IF END-IF                                     00002410
             WHEN 016                                                   00002420
               MOVE 913 TO WS-MIN                                       00002430
               MOVE 40140 TO WS-MAX                                     00002440
               MOVE 0.0677 TO WS-RATE                                   00002450
               IF VP-STATE NOT = 'A'                                    00002460
                   MOVE 'VP0002' TO VP-RESULT                           00002470
               ELSE IF VP-CHANNEL NOT = 'S'                             00002480
                   MOVE 'VP0003' TO VP-RESULT                           00002490
               ELSE IF VP-AMOUNT < WS-MIN                               00002500
                    OR VP-AMOUNT > WS-MAX                               00002510
                   MOVE 'VP0004' TO VP-RESULT                           00002520
               ELSE                                                     00002530
                   MOVE WS-RATE TO VP-RATE                              00002540
               END-IF END-IF END-IF                                     00002550
             WHEN 017                                                   00002560
               MOVE 920 TO WS-MIN                                       00002570
               MOVE 40184 TO WS-MAX                                     00002580
               MOVE 0.0688 TO WS-RATE                                   00002590
               IF VP-STATE NOT = 'A'                                    00002600
                   MOVE 'VP0002' TO VP-RESULT                           00002610
               ELSE IF VP-CHANNEL NOT = 'T'                             00002620
                   MOVE 'VP0003' TO VP-RESULT                           00002630
               ELSE IF VP-AMOUNT < WS-MIN                               00002640
                    OR VP-AMOUNT > WS-MAX                               00002650
                   MOVE 'VP0004' TO VP-RESULT                           00002660
               ELSE                                                     00002670
                   MOVE WS-RATE TO VP-RATE                              00002680
               END-IF END-IF END-IF                                     00002690
             WHEN 018                                                   00002700
               MOVE 927 TO WS-MIN                                       00002710
               MOVE 40228 TO WS-MAX                                     00002720
               MOVE 0.0699 TO WS-RATE                                   00002730
               IF VP-STATE NOT = 'A'                                    00002740
                   MOVE 'VP0002' TO VP-RESULT                           00002750
               ELSE IF VP-CHANNEL NOT = 'D'                             00002760
                   MOVE 'VP0003' TO VP-RESULT                           00002770
               ELSE IF VP-AMOUNT < WS-MIN                               00002780
                    OR VP-AMOUNT > WS-MAX                               00002790
                   MOVE 'VP0004' TO VP-RESULT                           00002800
               ELSE                                                     00002810
                   MOVE WS-RATE TO VP-RATE                              00002820
               END-IF END-IF END-IF                                     00002830
             WHEN 019                                                   00002840
               MOVE 934 TO WS-MIN                                       00002850
               MOVE 40272 TO WS-MAX                                     00002860
               MOVE 0.0710 TO WS-RATE                                   00002870
               IF VP-STATE NOT = 'A'                                    00002880
                   MOVE 'VP0002' TO VP-RESULT                           00002890
               ELSE IF VP-CHANNEL NOT = 'S'                             00002900
                   MOVE 'VP0003' TO VP-RESULT                           00002910
               ELSE IF VP-AMOUNT < WS-MIN                               00002920
                    OR VP-AMOUNT > WS-MAX                               00002930
                   MOVE 'VP0004' TO VP-RESULT                           00002940
               ELSE                                                     00002950
                   MOVE WS-RATE TO VP-RATE                              00002960
               END-IF END-IF END-IF                                     00002970
             WHEN 020                                                   00002980
               MOVE 941 TO WS-MIN                                       00002990
               MOVE 40316 TO WS-MAX                                     00003000
               MOVE 0.0721 TO WS-RATE                                   00003010
               IF VP-STATE NOT = 'A'                                    00003020
                   MOVE 'VP0002' TO VP-RESULT                           00003030
               ELSE IF VP-CHANNEL NOT = 'T'                             00003040
                   MOVE 'VP0003' TO VP-RESULT                           00003050
               ELSE IF VP-AMOUNT < WS-MIN                               00003060
                    OR VP-AMOUNT > WS-MAX                               00003070
                   MOVE 'VP0004' TO VP-RESULT                           00003080
               ELSE                                                     00003090
                   MOVE WS-RATE TO VP-RATE                              00003100
               END-IF END-IF END-IF                                     00003110
             WHEN 021                                                   00003120
               MOVE 948 TO WS-MIN                                       00003130
               MOVE 40360 TO WS-MAX                                     00003140
               MOVE 0.0732 TO WS-RATE                                   00003150
               IF VP-STATE NOT = 'A'                                    00003160
                   MOVE 'VP0002' TO VP-RESULT                           00003170
               ELSE IF VP-CHANNEL NOT = 'D'                             00003180
                   MOVE 'VP0003' TO VP-RESULT                           00003190
               ELSE IF VP-AMOUNT < WS-MIN                               00003200
                    OR VP-AMOUNT > WS-MAX                               00003210
                   MOVE 'VP0004' TO VP-RESULT                           00003220
               ELSE                                                     00003230
                   MOVE WS-RATE TO VP-RATE                              00003240
               END-IF END-IF END-IF                                     00003250
             WHEN 022                                                   00003260
               MOVE 955 TO WS-MIN                                       00003270
               MOVE 40404 TO WS-MAX                                     00003280
               MOVE 0.0743 TO WS-RATE                                   00003290
               IF VP-STATE NOT = 'A'                                    00003300
                   MOVE 'VP0002' TO VP-RESULT                           00003310
               ELSE IF VP-CHANNEL NOT = 'S'                             00003320
                   MOVE 'VP0003' TO VP-RESULT                           00003330
               ELSE IF VP-AMOUNT < WS-MIN                               00003340
                    OR VP-AMOUNT > WS-MAX                               00003350
                   MOVE 'VP0004' TO VP-RESULT                           00003360
               ELSE                                                     00003370
                   MOVE WS-RATE TO VP-RATE                              00003380
               END-IF END-IF END-IF                                     00003390
             WHEN 023                                                   00003400
               MOVE 962 TO WS-MIN                                       00003410
               MOVE 40448 TO WS-MAX                                     00003420
               MOVE 0.0754 TO WS-RATE                                   00003430
               IF VP-STATE NOT = 'A'                                    00003440
                   MOVE 'VP0002' TO VP-RESULT                           00003450
               ELSE IF VP-CHANNEL NOT = 'T'                             00003460
                   MOVE 'VP0003' TO VP-RESULT                           00003470
               ELSE IF VP-AMOUNT < WS-MIN                               00003480
                    OR VP-AMOUNT > WS-MAX                               00003490
                   MOVE 'VP0004' TO VP-RESULT                           00003500
               ELSE                                                     00003510
                   MOVE WS-RATE TO VP-RATE                              00003520
               END-IF END-IF END-IF                                     00003530
             WHEN 024                                                   00003540
               MOVE 969 TO WS-MIN                                       00003550
               MOVE 40492 TO WS-MAX                                     00003560
               MOVE 0.0765 TO WS-RATE                                   00003570
               IF VP-STATE NOT = 'A'                                    00003580
                   MOVE 'VP0002' TO VP-RESULT                           00003590
               ELSE IF VP-CHANNEL NOT = 'D'                             00003600
                   MOVE 'VP0003' TO VP-RESULT                           00003610
               ELSE IF VP-AMOUNT < WS-MIN                               00003620
                    OR VP-AMOUNT > WS-MAX                               00003630
                   MOVE 'VP0004' TO VP-RESULT                           00003640
               ELSE                                                     00003650
                   MOVE WS-RATE TO VP-RATE                              00003660
               END-IF END-IF END-IF                                     00003670
             WHEN 025                                                   00003680
               MOVE 976 TO WS-MIN                                       00003690
               MOVE 40536 TO WS-MAX                                     00003700
               MOVE 0.0776 TO WS-RATE                                   00003710
               IF VP-STATE NOT = 'A'                                    00003720
                   MOVE 'VP0002' TO VP-RESULT                           00003730
               ELSE IF VP-CHANNEL NOT = 'S'                             00003740
                   MOVE 'VP0003' TO VP-RESULT                           00003750
               ELSE IF VP-AMOUNT < WS-MIN                               00003760
                    OR VP-AMOUNT > WS-MAX                               00003770
                   MOVE 'VP0004' TO VP-RESULT                           00003780
               ELSE                                                     00003790
                   MOVE WS-RATE TO VP-RATE                              00003800
               END-IF END-IF END-IF                                     00003810
             WHEN 026                                                   00003820
               MOVE 983 TO WS-MIN                                       00003830
               MOVE 40580 TO WS-MAX                                     00003840
               MOVE 0.0787 TO WS-RATE                                   00003850
               IF VP-STATE NOT = 'A'                                    00003860
                   MOVE 'VP0002' TO VP-RESULT                           00003870
               ELSE IF VP-CHANNEL NOT = 'T'                             00003880
                   MOVE 'VP0003' TO VP-RESULT                           00003890
               ELSE IF VP-AMOUNT < WS-MIN                               00003900
                    OR VP-AMOUNT > WS-MAX                               00003910
                   MOVE 'VP0004' TO VP-RESULT                           00003920
               ELSE                                                     00003930
                   MOVE WS-RATE TO VP-RATE                              00003940
               END-IF END-IF END-IF                                     00003950
             WHEN 027                                                   00003960
               MOVE 990 TO WS-MIN                                       00003970
               MOVE 40624 TO WS-MAX                                     00003980
               MOVE 0.0798 TO WS-RATE                                   00003990
               IF VP-STATE NOT = 'A'                                    00004000
                   MOVE 'VP0002' TO VP-RESULT                           00004010
               ELSE IF VP-CHANNEL NOT = 'D'                             00004020
                   MOVE 'VP0003' TO VP-RESULT                           00004030
               ELSE IF VP-AMOUNT < WS-MIN                               00004040
                    OR VP-AMOUNT > WS-MAX                               00004050
                   MOVE 'VP0004' TO VP-RESULT                           00004060
               ELSE                                                     00004070
                   MOVE WS-RATE TO VP-RATE                              00004080
               END-IF END-IF END-IF                                     00004090
             WHEN 028                                                   00004100
               MOVE 997 TO WS-MIN                                       00004110
               MOVE 40668 TO WS-MAX                                     00004120
               MOVE 0.0809 TO WS-RATE                                   00004130
               IF VP-STATE NOT = 'A'                                    00004140
                   MOVE 'VP0002' TO VP-RESULT                           00004150
               ELSE IF VP-CHANNEL NOT = 'S'                             00004160
                   MOVE 'VP0003' TO VP-RESULT                           00004170
               ELSE IF VP-AMOUNT < WS-MIN                               00004180
                    OR VP-AMOUNT > WS-MAX                               00004190
                   MOVE 'VP0004' TO VP-RESULT                           00004200
               ELSE                                                     00004210
                   MOVE WS-RATE TO VP-RATE                              00004220
               END-IF END-IF END-IF                                     00004230
             WHEN 029                                                   00004240
               MOVE 4 TO WS-MIN                                         00004250
               MOVE 39712 TO WS-MAX                                     00004260
               MOVE 0.0820 TO WS-RATE                                   00004270
               IF VP-STATE NOT = 'A'                                    00004280
                   MOVE 'VP0002' TO VP-RESULT                           00004290
               ELSE IF VP-CHANNEL NOT = 'T'                             00004300
                   MOVE 'VP0003' TO VP-RESULT                           00004310
               ELSE IF VP-AMOUNT < WS-MIN                               00004320
                    OR VP-AMOUNT > WS-MAX                               00004330
                   MOVE 'VP0004' TO VP-RESULT                           00004340
               ELSE                                                     00004350
                   MOVE WS-RATE TO VP-RATE                              00004360
               END-IF END-IF END-IF                                     00004370
             WHEN 030                                                   00004380
               MOVE 11 TO WS-MIN                                        00004390
               MOVE 39756 TO WS-MAX                                     00004400
               MOVE 0.0831 TO WS-RATE                                   00004410
               IF VP-STATE NOT = 'A'                                    00004420
                   MOVE 'VP0002' TO VP-RESULT                           00004430
               ELSE IF VP-CHANNEL NOT = 'D'                             00004440
                   MOVE 'VP0003' TO VP-RESULT                           00004450
               ELSE IF VP-AMOUNT < WS-MIN                               00004460
                    OR VP-AMOUNT > WS-MAX                               00004470
                   MOVE 'VP0004' TO VP-RESULT                           00004480
               ELSE                                                     00004490
                   MOVE WS-RATE TO VP-RATE                              00004500
               END-IF END-IF END-IF                                     00004510
             WHEN 031                                                   00004520
               MOVE 18 TO WS-MIN                                        00004530
               MOVE 39800 TO WS-MAX                                     00004540
               MOVE 0.0842 TO WS-RATE                                   00004550
               IF VP-STATE NOT = 'A'                                    00004560
                   MOVE 'VP0002' TO VP-RESULT                           00004570
               ELSE IF VP-CHANNEL NOT = 'S'                             00004580
                   MOVE 'VP0003' TO VP-RESULT                           00004590
               ELSE IF VP-AMOUNT < WS-MIN                               00004600
                    OR VP-AMOUNT > WS-MAX                               00004610
                   MOVE 'VP0004' TO VP-RESULT                           00004620
               ELSE                                                     00004630
                   MOVE WS-RATE TO VP-RATE                              00004640
               END-IF END-IF END-IF                                     00004650
             WHEN 032                                                   00004660
               MOVE 25 TO WS-MIN                                        00004670
               MOVE 39844 TO WS-MAX                                     00004680
               MOVE 0.0853 TO WS-RATE                                   00004690
               IF VP-STATE NOT = 'A'                                    00004700
                   MOVE 'VP0002' TO VP-RESULT                           00004710
               ELSE IF VP-CHANNEL NOT = 'T'                             00004720
                   MOVE 'VP0003' TO VP-RESULT                           00004730
               ELSE IF VP-AMOUNT < WS-MIN                               00004740
                    OR VP-AMOUNT > WS-MAX                               00004750
                   MOVE 'VP0004' TO VP-RESULT                           00004760
               ELSE                                                     00004770
                   MOVE WS-RATE TO VP-RATE                              00004780
               END-IF END-IF END-IF                                     00004790
             WHEN 033                                                   00004800
               MOVE 32 TO WS-MIN                                        00004810
               MOVE 39888 TO WS-MAX                                     00004820
               MOVE 0.0864 TO WS-RATE                                   00004830
               IF VP-STATE NOT = 'A'                                    00004840
                   MOVE 'VP0002' TO VP-RESULT                           00004850
               ELSE IF VP-CHANNEL NOT = 'D'                             00004860
                   MOVE 'VP0003' TO VP-RESULT                           00004870
               ELSE IF VP-AMOUNT < WS-MIN                               00004880
                    OR VP-AMOUNT > WS-MAX                               00004890
                   MOVE 'VP0004' TO VP-RESULT                           00004900
               ELSE                                                     00004910
                   MOVE WS-RATE TO VP-RATE                              00004920
               END-IF END-IF END-IF                                     00004930
             WHEN 034                                                   00004940
               MOVE 39 TO WS-MIN                                        00004950
               MOVE 39932 TO WS-MAX                                     00004960
               MOVE 0.0875 TO WS-RATE                                   00004970
               IF VP-STATE NOT = 'A'                                    00004980
                   MOVE 'VP0002' TO VP-RESULT                           00004990
               ELSE IF VP-CHANNEL NOT = 'S'                             00005000
                   MOVE 'VP0003' TO VP-RESULT                           00005010
               ELSE IF VP-AMOUNT < WS-MIN                               00005020
                    OR VP-AMOUNT > WS-MAX                               00005030
                   MOVE 'VP0004' TO VP-RESULT                           00005040
               ELSE                                                     00005050
                   MOVE WS-RATE TO VP-RATE                              00005060
               END-IF END-IF END-IF                                     00005070
             WHEN 035                                                   00005080
               MOVE 46 TO WS-MIN                                        00005090
               MOVE 39976 TO WS-MAX                                     00005100
               MOVE 0.0886 TO WS-RATE                                   00005110
               IF VP-STATE NOT = 'A'                                    00005120
                   MOVE 'VP0002' TO VP-RESULT                           00005130
               ELSE IF VP-CHANNEL NOT = 'T'                             00005140
                   MOVE 'VP0003' TO VP-RESULT                           00005150
               ELSE IF VP-AMOUNT < WS-MIN                               00005160
                    OR VP-AMOUNT > WS-MAX                               00005170
                   MOVE 'VP0004' TO VP-RESULT                           00005180
               ELSE                                                     00005190
                   MOVE WS-RATE TO VP-RATE                              00005200
               END-IF END-IF END-IF                                     00005210
             WHEN 036                                                   00005220
               MOVE 53 TO WS-MIN                                        00005230
               MOVE 40020 TO WS-MAX                                     00005240
               MOVE 0.0897 TO WS-RATE                                   00005250
               IF VP-STATE NOT = 'A'                                    00005260
                   MOVE 'VP0002' TO VP-RESULT                           00005270
               ELSE IF VP-CHANNEL NOT = 'D'                             00005280
                   MOVE 'VP0003' TO VP-RESULT                           00005290
               ELSE IF VP-AMOUNT < WS-MIN                               00005300
                    OR VP-AMOUNT > WS-MAX                               00005310
                   MOVE 'VP0004' TO VP-RESULT                           00005320
               ELSE                                                     00005330
                   MOVE WS-RATE TO VP-RATE                              00005340
               END-IF END-IF END-IF                                     00005350
             WHEN 037                                                   00005360
               MOVE 60 TO WS-MIN                                        00005370
               MOVE 40064 TO WS-MAX                                     00005380
               MOVE 0.0908 TO WS-RATE                                   00005390
               IF VP-STATE NOT = 'A'                                    00005400
                   MOVE 'VP0002' TO VP-RESULT                           00005410
               ELSE IF VP-CHANNEL NOT = 'S'                             00005420
                   MOVE 'VP0003' TO VP-RESULT                           00005430
               ELSE IF VP-AMOUNT < WS-MIN                               00005440
                    OR VP-AMOUNT > WS-MAX                               00005450
                   MOVE 'VP0004' TO VP-RESULT                           00005460
               ELSE                                                     00005470
                   MOVE WS-RATE TO VP-RATE                              00005480
               END-IF END-IF END-IF                                     00005490
             WHEN 038                                                   00005500
               MOVE 67 TO WS-MIN                                        00005510
               MOVE 40108 TO WS-MAX                                     00005520
               MOVE 0.0919 TO WS-RATE                                   00005530
               IF VP-STATE NOT = 'A'                                    00005540
                   MOVE 'VP0002' TO VP-RESULT                           00005550
               ELSE IF VP-CHANNEL NOT = 'T'                             00005560
                   MOVE 'VP0003' TO VP-RESULT                           00005570
               ELSE IF VP-AMOUNT < WS-MIN                               00005580
                    OR VP-AMOUNT > WS-MAX                               00005590
                   MOVE 'VP0004' TO VP-RESULT                           00005600
               ELSE                                                     00005610
                   MOVE WS-RATE TO VP-RATE                              00005620
               END-IF END-IF END-IF                                     00005630
             WHEN 039                                                   00005640
               MOVE 74 TO WS-MIN                                        00005650
               MOVE 40152 TO WS-MAX                                     00005660
               MOVE 0.0930 TO WS-RATE                                   00005670
               IF VP-STATE NOT = 'A'                                    00005680
                   MOVE 'VP0002' TO VP-RESULT                           00005690
               ELSE IF VP-CHANNEL NOT = 'D'                             00005700
                   MOVE 'VP0003' TO VP-RESULT                           00005710
               ELSE IF VP-AMOUNT < WS-MIN                               00005720
                    OR VP-AMOUNT > WS-MAX                               00005730
                   MOVE 'VP0004' TO VP-RESULT                           00005740
               ELSE                                                     00005750
                   MOVE WS-RATE TO VP-RATE                              00005760
               END-IF END-IF END-IF                                     00005770
             WHEN 040                                                   00005780
               MOVE 81 TO WS-MIN                                        00005790
               MOVE 40196 TO WS-MAX                                     00005800
               MOVE 0.0941 TO WS-RATE                                   00005810
               IF VP-STATE NOT = 'A'                                    00005820
                   MOVE 'VP0002' TO VP-RESULT                           00005830
               ELSE IF VP-CHANNEL NOT = 'S'                             00005840
                   MOVE 'VP0003' TO VP-RESULT                           00005850
               ELSE IF VP-AMOUNT < WS-MIN                               00005860
                    OR VP-AMOUNT > WS-MAX                               00005870
                   MOVE 'VP0004' TO VP-RESULT                           00005880
               ELSE                                                     00005890
                   MOVE WS-RATE TO VP-RATE                              00005900
               END-IF END-IF END-IF                                     00005910
             WHEN 041                                                   00005920
               MOVE 88 TO WS-MIN                                        00005930
               MOVE 40240 TO WS-MAX                                     00005940
               MOVE 0.0952 TO WS-RATE                                   00005950
               IF VP-STATE NOT = 'A'                                    00005960
                   MOVE 'VP0002' TO VP-RESULT                           00005970
               ELSE IF VP-CHANNEL NOT = 'T'                             00005980
                   MOVE 'VP0003' TO VP-RESULT                           00005990
               ELSE IF VP-AMOUNT < WS-MIN                               00006000
                    OR VP-AMOUNT > WS-MAX                               00006010
                   MOVE 'VP0004' TO VP-RESULT                           00006020
               ELSE                                                     00006030
                   MOVE WS-RATE TO VP-RATE                              00006040
               END-IF END-IF END-IF                                     00006050
             WHEN 042                                                   00006060
               MOVE 95 TO WS-MIN                                        00006070
               MOVE 40284 TO WS-MAX                                     00006080
               MOVE 0.0963 TO WS-RATE                                   00006090
               IF VP-STATE NOT = 'A'                                    00006100
                   MOVE 'VP0002' TO VP-RESULT                           00006110
               ELSE IF VP-CHANNEL NOT = 'D'                             00006120
                   MOVE 'VP0003' TO VP-RESULT                           00006130
               ELSE IF VP-AMOUNT < WS-MIN                               00006140
                    OR VP-AMOUNT > WS-MAX                               00006150
                   MOVE 'VP0004' TO VP-RESULT                           00006160
               ELSE                                                     00006170
                   MOVE WS-RATE TO VP-RATE                              00006180
               END-IF END-IF END-IF                                     00006190
             WHEN 043                                                   00006200
               MOVE 102 TO WS-MIN                                       00006210
               MOVE 40328 TO WS-MAX                                     00006220
               MOVE 0.0974 TO WS-RATE                                   00006230
               IF VP-STATE NOT = 'A'                                    00006240
                   MOVE 'VP0002' TO VP-RESULT                           00006250
               ELSE IF VP-CHANNEL NOT = 'S'                             00006260
                   MOVE 'VP0003' TO VP-RESULT                           00006270
               ELSE IF VP-AMOUNT < WS-MIN                               00006280
                    OR VP-AMOUNT > WS-MAX                               00006290
                   MOVE 'VP0004' TO VP-RESULT                           00006300
               ELSE                                                     00006310
                   MOVE WS-RATE TO VP-RATE                              00006320
               END-IF END-IF END-IF                                     00006330
             WHEN 044                                                   00006340
               MOVE 109 TO WS-MIN                                       00006350
               MOVE 40372 TO WS-MAX                                     00006360
               MOVE 0.0985 TO WS-RATE                                   00006370
               IF VP-STATE NOT = 'A'                                    00006380
                   MOVE 'VP0002' TO VP-RESULT                           00006390
               ELSE IF VP-CHANNEL NOT = 'T'                             00006400
                   MOVE 'VP0003' TO VP-RESULT                           00006410
               ELSE IF VP-AMOUNT < WS-MIN                               00006420
                    OR VP-AMOUNT > WS-MAX                               00006430
                   MOVE 'VP0004' TO VP-RESULT                           00006440
               ELSE                                                     00006450
                   MOVE WS-RATE TO VP-RATE                              00006460
               END-IF END-IF END-IF                                     00006470
             WHEN 045                                                   00006480
               MOVE 116 TO WS-MIN                                       00006490
               MOVE 40416 TO WS-MAX                                     00006500
               MOVE 0.0996 TO WS-RATE                                   00006510
               IF VP-STATE NOT = 'A'                                    00006520
                   MOVE 'VP0002' TO VP-RESULT                           00006530
               ELSE IF VP-CHANNEL NOT = 'D'                             00006540
                   MOVE 'VP0003' TO VP-RESULT                           00006550
               ELSE IF VP-AMOUNT < WS-MIN                               00006560
                    OR VP-AMOUNT > WS-MAX                               00006570
                   MOVE 'VP0004' TO VP-RESULT                           00006580
               ELSE                                                     00006590
                   MOVE WS-RATE TO VP-RATE                              00006600
               END-IF END-IF END-IF                                     00006610
             WHEN 046                                                   00006620
               MOVE 123 TO WS-MIN                                       00006630
               MOVE 40460 TO WS-MAX                                     00006640
               MOVE 0.1007 TO WS-RATE                                   00006650
               IF VP-STATE NOT = 'A'                                    00006660
                   MOVE 'VP0002' TO VP-RESULT                           00006670
               ELSE IF VP-CHANNEL NOT = 'S'                             00006680
                   MOVE 'VP0003' TO VP-RESULT                           00006690
               ELSE IF VP-AMOUNT < WS-MIN                               00006700
                    OR VP-AMOUNT > WS-MAX                               00006710
                   MOVE 'VP0004' TO VP-RESULT                           00006720
               ELSE                                                     00006730
                   MOVE WS-RATE TO VP-RATE                              00006740
               END-IF END-IF END-IF                                     00006750
             WHEN 047                                                   00006760
               MOVE 130 TO WS-MIN                                       00006770
               MOVE 40504 TO WS-MAX                                     00006780
               MOVE 0.1018 TO WS-RATE                                   00006790
               IF VP-STATE NOT = 'A'                                    00006800
                   MOVE 'VP0002' TO VP-RESULT                           00006810
               ELSE IF VP-CHANNEL NOT = 'T'                             00006820
                   MOVE 'VP0003' TO VP-RESULT                           00006830
               ELSE IF VP-AMOUNT < WS-MIN                               00006840
                    OR VP-AMOUNT > WS-MAX                               00006850
                   MOVE 'VP0004' TO VP-RESULT                           00006860
               ELSE                                                     00006870
                   MOVE WS-RATE TO VP-RATE                              00006880
               END-IF END-IF END-IF                                     00006890
             WHEN 048                                                   00006900
               MOVE 137 TO WS-MIN                                       00006910
               MOVE 40548 TO WS-MAX                                     00006920
               MOVE 0.1029 TO WS-RATE                                   00006930
               IF VP-STATE NOT = 'A'                                    00006940
                   MOVE 'VP0002' TO VP-RESULT                           00006950
               ELSE IF VP-CHANNEL NOT = 'D'                             00006960
                   MOVE 'VP0003' TO VP-RESULT                           00006970
               ELSE IF VP-AMOUNT < WS-MIN                               00006980
                    OR VP-AMOUNT > WS-MAX                               00006990
                   MOVE 'VP0004' TO VP-RESULT                           00007000
               ELSE                                                     00007010
                   MOVE WS-RATE TO VP-RATE                              00007020
               END-IF END-IF END-IF                                     00007030
             WHEN 049                                                   00007040
               MOVE 144 TO WS-MIN                                       00007050
               MOVE 40592 TO WS-MAX                                     00007060
               MOVE 0.1040 TO WS-RATE                                   00007070
               IF VP-STATE NOT = 'A'                                    00007080
                   MOVE 'VP0002' TO VP-RESULT                           00007090
               ELSE IF VP-CHANNEL NOT = 'S'                             00007100
                   MOVE 'VP0003' TO VP-RESULT                           00007110
               ELSE IF VP-AMOUNT < WS-MIN                               00007120
                    OR VP-AMOUNT > WS-MAX                               00007130
                   MOVE 'VP0004' TO VP-RESULT                           00007140
               ELSE                                                     00007150
                   MOVE WS-RATE TO VP-RATE                              00007160
               END-IF END-IF END-IF                                     00007170
             WHEN 050                                                   00007180
               MOVE 151 TO WS-MIN                                       00007190
               MOVE 40636 TO WS-MAX                                     00007200
               MOVE 0.1051 TO WS-RATE                                   00007210
               IF VP-STATE NOT = 'A'                                    00007220
                   MOVE 'VP0002' TO VP-RESULT                           00007230
               ELSE IF VP-CHANNEL NOT = 'T'                             00007240
                   MOVE 'VP0003' TO VP-RESULT                           00007250
               ELSE IF VP-AMOUNT < WS-MIN                               00007260
                    OR VP-AMOUNT > WS-MAX                               00007270
                   MOVE 'VP0004' TO VP-RESULT                           00007280
               ELSE                                                     00007290
                   MOVE WS-RATE TO VP-RATE                              00007300
               END-IF END-IF END-IF                                     00007310
             WHEN 051                                                   00007320
               MOVE 158 TO WS-MIN                                       00007330
               MOVE 40680 TO WS-MAX                                     00007340
               MOVE 0.1062 TO WS-RATE                                   00007350
               IF VP-STATE NOT = 'A'                                    00007360
                   MOVE 'VP0002' TO VP-RESULT                           00007370
               ELSE IF VP-CHANNEL NOT = 'D'                             00007380
                   MOVE 'VP0003' TO VP-RESULT                           00007390
               ELSE IF VP-AMOUNT < WS-MIN                               00007400
                    OR VP-AMOUNT > WS-MAX                               00007410
                   MOVE 'VP0004' TO VP-RESULT                           00007420
               ELSE                                                     00007430
                   MOVE WS-RATE TO VP-RATE                              00007440
               END-IF END-IF END-IF                                     00007450
             WHEN 052                                                   00007460
               MOVE 165 TO WS-MIN                                       00007470
               MOVE 40724 TO WS-MAX                                     00007480
               MOVE 0.1073 TO WS-RATE                                   00007490
               IF VP-STATE NOT = 'A'                                    00007500
                   MOVE 'VP0002' TO VP-RESULT                           00007510
               ELSE IF VP-CHANNEL NOT = 'S'                             00007520
                   MOVE 'VP0003' TO VP-RESULT                           00007530
               ELSE IF VP-AMOUNT < WS-MIN                               00007540
                    OR VP-AMOUNT > WS-MAX                               00007550
                   MOVE 'VP0004' TO VP-RESULT                           00007560
               ELSE                                                     00007570
                   MOVE WS-RATE TO VP-RATE                              00007580
               END-IF END-IF END-IF                                     00007590
             WHEN 053                                                   00007600
               MOVE 172 TO WS-MIN                                       00007610
               MOVE 40768 TO WS-MAX                                     00007620
               MOVE 0.1084 TO WS-RATE                                   00007630
               IF VP-STATE NOT = 'A'                                    00007640
                   MOVE 'VP0002' TO VP-RESULT                           00007650
               ELSE IF VP-CHANNEL NOT = 'T'                             00007660
                   MOVE 'VP0003' TO VP-RESULT                           00007670
               ELSE IF VP-AMOUNT < WS-MIN                               00007680
                    OR VP-AMOUNT > WS-MAX                               00007690
                   MOVE 'VP0004' TO VP-RESULT                           00007700
               ELSE                                                     00007710
                   MOVE WS-RATE TO VP-RATE                              00007720
               END-IF END-IF END-IF                                     00007730
             WHEN 054                                                   00007740
               MOVE 179 TO WS-MIN                                       00007750
               MOVE 40812 TO WS-MAX                                     00007760
               MOVE 0.1095 TO WS-RATE                                   00007770
               IF VP-STATE NOT = 'A'                                    00007780
                   MOVE 'VP0002' TO VP-RESULT                           00007790
               ELSE IF VP-CHANNEL NOT = 'D'                             00007800
                   MOVE 'VP0003' TO VP-RESULT                           00007810
               ELSE IF VP-AMOUNT < WS-MIN                               00007820
                    OR VP-AMOUNT > WS-MAX                               00007830
                   MOVE 'VP0004' TO VP-RESULT                           00007840
               ELSE                                                     00007850
                   MOVE WS-RATE TO VP-RATE                              00007860
               END-IF END-IF END-IF                                     00007870
             WHEN 055                                                   00007880
               MOVE 186 TO WS-MIN                                       00007890
               MOVE 40856 TO WS-MAX                                     00007900
               MOVE 0.1106 TO WS-RATE                                   00007910
               IF VP-STATE NOT = 'A'                                    00007920
                   MOVE 'VP0002' TO VP-RESULT                           00007930
               ELSE IF VP-CHANNEL NOT = 'S'                             00007940
                   MOVE 'VP0003' TO VP-RESULT                           00007950
               ELSE IF VP-AMOUNT < WS-MIN                               00007960
                    OR VP-AMOUNT > WS-MAX                               00007970
                   MOVE 'VP0004' TO VP-RESULT                           00007980
               ELSE                                                     00007990
                   MOVE WS-RATE TO VP-RATE                              00008000
               END-IF END-IF END-IF                                     00008010
             WHEN 056                                                   00008020
               MOVE 193 TO WS-MIN                                       00008030
               MOVE 40900 TO WS-MAX                                     00008040
               MOVE 0.1117 TO WS-RATE                                   00008050
               IF VP-STATE NOT = 'A'                                    00008060
                   MOVE 'VP0002' TO VP-RESULT                           00008070
               ELSE IF VP-CHANNEL NOT = 'T'                             00008080
                   MOVE 'VP0003' TO VP-RESULT                           00008090
               ELSE IF VP-AMOUNT < WS-MIN                               00008100
                    OR VP-AMOUNT > WS-MAX                               00008110
                   MOVE 'VP0004' TO VP-RESULT                           00008120
               ELSE                                                     00008130
                   MOVE WS-RATE TO VP-RATE                              00008140
               END-IF END-IF END-IF                                     00008150
             WHEN 057                                                   00008160
               MOVE 200 TO WS-MIN                                       00008170
               MOVE 40944 TO WS-MAX                                     00008180
               MOVE 0.1128 TO WS-RATE                                   00008190
               IF VP-STATE NOT = 'A'                                    00008200
                   MOVE 'VP0002' TO VP-RESULT                           00008210
               ELSE IF VP-CHANNEL NOT = 'D'                             00008220
                   MOVE 'VP0003' TO VP-RESULT                           00008230
               ELSE IF VP-AMOUNT < WS-MIN                               00008240
                    OR VP-AMOUNT > WS-MAX                               00008250
                   MOVE 'VP0004' TO VP-RESULT                           00008260
               ELSE                                                     00008270
                   MOVE WS-RATE TO VP-RATE                              00008280
               END-IF END-IF END-IF                                     00008290
             WHEN 058                                                   00008300
               MOVE 207 TO WS-MIN                                       00008310
               MOVE 40988 TO WS-MAX                                     00008320
               MOVE 0.1139 TO WS-RATE                                   00008330
               IF VP-STATE NOT = 'A'                                    00008340
                   MOVE 'VP0002' TO VP-RESULT                           00008350
               ELSE IF VP-CHANNEL NOT = 'S'                             00008360
                   MOVE 'VP0003' TO VP-RESULT                           00008370
               ELSE IF VP-AMOUNT < WS-MIN                               00008380
                    OR VP-AMOUNT > WS-MAX                               00008390
                   MOVE 'VP0004' TO VP-RESULT                           00008400
               ELSE                                                     00008410
                   MOVE WS-RATE TO VP-RATE                              00008420
               END-IF END-IF END-IF                                     00008430
             WHEN 059                                                   00008440
               MOVE 214 TO WS-MIN                                       00008450
               MOVE 41032 TO WS-MAX                                     00008460
               MOVE 0.1150 TO WS-RATE                                   00008470
               IF VP-STATE NOT = 'A'                                    00008480
                   MOVE 'VP0002' TO VP-RESULT                           00008490
               ELSE IF VP-CHANNEL NOT = 'T'                             00008500
                   MOVE 'VP0003' TO VP-RESULT                           00008510
               ELSE IF VP-AMOUNT < WS-MIN                               00008520
                    OR VP-AMOUNT > WS-MAX                               00008530
                   MOVE 'VP0004' TO VP-RESULT                           00008540
               ELSE                                                     00008550
                   MOVE WS-RATE TO VP-RATE                              00008560
               END-IF END-IF END-IF                                     00008570
             WHEN 060                                                   00008580
               MOVE 221 TO WS-MIN                                       00008590
               MOVE 41076 TO WS-MAX                                     00008600
               MOVE 0.1161 TO WS-RATE                                   00008610
               IF VP-STATE NOT = 'A'                                    00008620
                   MOVE 'VP0002' TO VP-RESULT                           00008630
               ELSE IF VP-CHANNEL NOT = 'D'                             00008640
                   MOVE 'VP0003' TO VP-RESULT                           00008650
               ELSE IF VP-AMOUNT < WS-MIN                               00008660
                    OR VP-AMOUNT > WS-MAX                               00008670
                   MOVE 'VP0004' TO VP-RESULT                           00008680
               ELSE                                                     00008690
                   MOVE WS-RATE TO VP-RATE                              00008700
               END-IF END-IF END-IF                                     00008710
             WHEN 061                                                   00008720
               MOVE 228 TO WS-MIN                                       00008730
               MOVE 41120 TO WS-MAX                                     00008740
               MOVE 0.1172 TO WS-RATE                                   00008750
               IF VP-STATE NOT = 'A'                                    00008760
                   MOVE 'VP0002' TO VP-RESULT                           00008770
               ELSE IF VP-CHANNEL NOT = 'S'                             00008780
                   MOVE 'VP0003' TO VP-RESULT                           00008790
               ELSE IF VP-AMOUNT < WS-MIN                               00008800
                    OR VP-AMOUNT > WS-MAX                               00008810
                   MOVE 'VP0004' TO VP-RESULT                           00008820
               ELSE                                                     00008830
                   MOVE WS-RATE TO VP-RATE                              00008840
               END-IF END-IF END-IF                                     00008850
             WHEN 062                                                   00008860
               MOVE 235 TO WS-MIN                                       00008870
               MOVE 41164 TO WS-MAX                                     00008880
               MOVE 0.1183 TO WS-RATE                                   00008890
               IF VP-STATE NOT = 'A'                                    00008900
                   MOVE 'VP0002' TO VP-RESULT                           00008910
               ELSE IF VP-CHANNEL NOT = 'T'                             00008920
                   MOVE 'VP0003' TO VP-RESULT                           00008930
               ELSE IF VP-AMOUNT < WS-MIN                               00008940
                    OR VP-AMOUNT > WS-MAX                               00008950
                   MOVE 'VP0004' TO VP-RESULT                           00008960
               ELSE                                                     00008970
                   MOVE WS-RATE TO VP-RATE                              00008980
               END-IF END-IF END-IF                                     00008990
             WHEN 063                                                   00009000
               MOVE 242 TO WS-MIN                                       00009010
               MOVE 41208 TO WS-MAX                                     00009020
               MOVE 0.1194 TO WS-RATE                                   00009030
               IF VP-STATE NOT = 'A'                                    00009040
                   MOVE 'VP0002' TO VP-RESULT                           00009050
               ELSE IF VP-CHANNEL NOT = 'D'                             00009060
                   MOVE 'VP0003' TO VP-RESULT                           00009070
               ELSE IF VP-AMOUNT < WS-MIN                               00009080
                    OR VP-AMOUNT > WS-MAX                               00009090
                   MOVE 'VP0004' TO VP-RESULT                           00009100
               ELSE                                                     00009110
                   MOVE WS-RATE TO VP-RATE                              00009120
               END-IF END-IF END-IF                                     00009130
             WHEN 064                                                   00009140
               MOVE 249 TO WS-MIN                                       00009150
               MOVE 41252 TO WS-MAX                                     00009160
               MOVE 0.1205 TO WS-RATE                                   00009170
               IF VP-STATE NOT = 'A'                                    00009180
                   MOVE 'VP0002' TO VP-RESULT                           00009190
               ELSE IF VP-CHANNEL NOT = 'S'                             00009200
                   MOVE 'VP0003' TO VP-RESULT                           00009210
               ELSE IF VP-AMOUNT < WS-MIN                               00009220
                    OR VP-AMOUNT > WS-MAX                               00009230
                   MOVE 'VP0004' TO VP-RESULT                           00009240
               ELSE                                                     00009250
                   MOVE WS-RATE TO VP-RATE                              00009260
               END-IF END-IF END-IF                                     00009270
             WHEN 065                                                   00009280
               MOVE 256 TO WS-MIN                                       00009290
               MOVE 41296 TO WS-MAX                                     00009300
               MOVE 0.1216 TO WS-RATE                                   00009310
               IF VP-STATE NOT = 'A'                                    00009320
                   MOVE 'VP0002' TO VP-RESULT                           00009330
               ELSE IF VP-CHANNEL NOT = 'T'                             00009340
                   MOVE 'VP0003' TO VP-RESULT                           00009350
               ELSE IF VP-AMOUNT < WS-MIN                               00009360
                    OR VP-AMOUNT > WS-MAX                               00009370
                   MOVE 'VP0004' TO VP-RESULT                           00009380
               ELSE                                                     00009390
                   MOVE WS-RATE TO VP-RATE                              00009400
               END-IF END-IF END-IF                                     00009410
             WHEN 066                                                   00009420
               MOVE 263 TO WS-MIN                                       00009430
               MOVE 41340 TO WS-MAX                                     00009440
               MOVE 0.1227 TO WS-RATE                                   00009450
               IF VP-STATE NOT = 'A'                                    00009460
                   MOVE 'VP0002' TO VP-RESULT                           00009470
               ELSE IF VP-CHANNEL NOT = 'D'                             00009480
                   MOVE 'VP0003' TO VP-RESULT                           00009490
               ELSE IF VP-AMOUNT < WS-MIN                               00009500
                    OR VP-AMOUNT > WS-MAX                               00009510
                   MOVE 'VP0004' TO VP-RESULT                           00009520
               ELSE                                                     00009530
                   MOVE WS-RATE TO VP-RATE                              00009540
               END-IF END-IF END-IF                                     00009550
             WHEN 067                                                   00009560
               MOVE 270 TO WS-MIN                                       00009570
               MOVE 41384 TO WS-MAX                                     00009580
               MOVE 0.1238 TO WS-RATE                                   00009590
               IF VP-STATE NOT = 'A'                                    00009600
                   MOVE 'VP0002' TO VP-RESULT                           00009610
               ELSE IF VP-CHANNEL NOT = 'S'                             00009620
                   MOVE 'VP0003' TO VP-RESULT                           00009630
               ELSE IF VP-AMOUNT < WS-MIN                               00009640
                    OR VP-AMOUNT > WS-MAX                               00009650
                   MOVE 'VP0004' TO VP-RESULT                           00009660
               ELSE                                                     00009670
                   MOVE WS-RATE TO VP-RATE                              00009680
               END-IF END-IF END-IF                                     00009690
             WHEN 068                                                   00009700
               MOVE 277 TO WS-MIN                                       00009710
               MOVE 41428 TO WS-MAX                                     00009720
               MOVE 0.1249 TO WS-RATE                                   00009730
               IF VP-STATE NOT = 'A'                                    00009740
                   MOVE 'VP0002' TO VP-RESULT                           00009750
               ELSE IF VP-CHANNEL NOT = 'T'                             00009760
                   MOVE 'VP0003' TO VP-RESULT                           00009770
               ELSE IF VP-AMOUNT < WS-MIN                               00009780
                    OR VP-AMOUNT > WS-MAX                               00009790
                   MOVE 'VP0004' TO VP-RESULT                           00009800
               ELSE                                                     00009810
                   MOVE WS-RATE TO VP-RATE                              00009820
               END-IF END-IF END-IF                                     00009830
             WHEN 069                                                   00009840
               MOVE 284 TO WS-MIN                                       00009850
               MOVE 41472 TO WS-MAX                                     00009860
               MOVE 0.1260 TO WS-RATE                                   00009870
               IF VP-STATE NOT = 'A'                                    00009880
                   MOVE 'VP0002' TO VP-RESULT                           00009890
               ELSE IF VP-CHANNEL NOT = 'D'                             00009900
                   MOVE 'VP0003' TO VP-RESULT                           00009910
               ELSE IF VP-AMOUNT < WS-MIN                               00009920
                    OR VP-AMOUNT > WS-MAX                               00009930
                   MOVE 'VP0004' TO VP-RESULT                           00009940
               ELSE                                                     00009950
                   MOVE WS-RATE TO VP-RATE                              00009960
               END-IF END-IF END-IF                                     00009970
             WHEN 070                                                   00009980
               MOVE 291 TO WS-MIN                                       00009990
               MOVE 41516 TO WS-MAX                                     00010000
               MOVE 0.1271 TO WS-RATE                                   00010010
               IF VP-STATE NOT = 'A'                                    00010020
                   MOVE 'VP0002' TO VP-RESULT                           00010030
               ELSE IF VP-CHANNEL NOT = 'S'                             00010040
                   MOVE 'VP0003' TO VP-RESULT                           00010050
               ELSE IF VP-AMOUNT < WS-MIN                               00010060
                    OR VP-AMOUNT > WS-MAX                               00010070
                   MOVE 'VP0004' TO VP-RESULT                           00010080
               ELSE                                                     00010090
                   MOVE WS-RATE TO VP-RATE                              00010100
               END-IF END-IF END-IF                                     00010110
             WHEN 071                                                   00010120
               MOVE 298 TO WS-MIN                                       00010130
               MOVE 41560 TO WS-MAX                                     00010140
               MOVE 0.1282 TO WS-RATE                                   00010150
               IF VP-STATE NOT = 'A'                                    00010160
                   MOVE 'VP0002' TO VP-RESULT                           00010170
               ELSE IF VP-CHANNEL NOT = 'T'                             00010180
                   MOVE 'VP0003' TO VP-RESULT                           00010190
               ELSE IF VP-AMOUNT < WS-MIN                               00010200
                    OR VP-AMOUNT > WS-MAX                               00010210
                   MOVE 'VP0004' TO VP-RESULT                           00010220
               ELSE                                                     00010230
                   MOVE WS-RATE TO VP-RATE                              00010240
               END-IF END-IF END-IF                                     00010250
             WHEN 072                                                   00010260
               MOVE 305 TO WS-MIN                                       00010270
               MOVE 41604 TO WS-MAX                                     00010280
               MOVE 0.1293 TO WS-RATE                                   00010290
               IF VP-STATE NOT = 'A'                                    00010300
                   MOVE 'VP0002' TO VP-RESULT                           00010310
               ELSE IF VP-CHANNEL NOT = 'D'                             00010320
                   MOVE 'VP0003' TO VP-RESULT                           00010330
               ELSE IF VP-AMOUNT < WS-MIN                               00010340
                    OR VP-AMOUNT > WS-MAX                               00010350
                   MOVE 'VP0004' TO VP-RESULT                           00010360
               ELSE                                                     00010370
                   MOVE WS-RATE TO VP-RATE                              00010380
               END-IF END-IF END-IF                                     00010390
             WHEN 073                                                   00010400
               MOVE 312 TO WS-MIN                                       00010410
               MOVE 41648 TO WS-MAX                                     00010420
               MOVE 0.1304 TO WS-RATE                                   00010430
               IF VP-STATE NOT = 'A'                                    00010440
                   MOVE 'VP0002' TO VP-RESULT                           00010450
               ELSE IF VP-CHANNEL NOT = 'S'                             00010460
                   MOVE 'VP0003' TO VP-RESULT                           00010470
               ELSE IF VP-AMOUNT < WS-MIN                               00010480
                    OR VP-AMOUNT > WS-MAX                               00010490
                   MOVE 'VP0004' TO VP-RESULT                           00010500
               ELSE                                                     00010510
                   MOVE WS-RATE TO VP-RATE                              00010520
               END-IF END-IF END-IF                                     00010530
             WHEN 074                                                   00010540
               MOVE 319 TO WS-MIN                                       00010550
               MOVE 41692 TO WS-MAX                                     00010560
               MOVE 0.1315 TO WS-RATE                                   00010570
               IF VP-STATE NOT = 'A'                                    00010580
                   MOVE 'VP0002' TO VP-RESULT                           00010590
               ELSE IF VP-CHANNEL NOT = 'T'                             00010600
                   MOVE 'VP0003' TO VP-RESULT                           00010610
               ELSE IF VP-AMOUNT < WS-MIN                               00010620
                    OR VP-AMOUNT > WS-MAX                               00010630
                   MOVE 'VP0004' TO VP-RESULT                           00010640
               ELSE                                                     00010650
                   MOVE WS-RATE TO VP-RATE                              00010660
               END-IF END-IF END-IF                                     00010670
             WHEN 075                                                   00010680
               MOVE 326 TO WS-MIN                                       00010690
               MOVE 41736 TO WS-MAX                                     00010700
               MOVE 0.1326 TO WS-RATE                                   00010710
               IF VP-STATE NOT = 'A'                                    00010720
                   MOVE 'VP0002' TO VP-RESULT                           00010730
               ELSE IF VP-CHANNEL NOT = 'D'                             00010740
                   MOVE 'VP0003' TO VP-RESULT                           00010750
               ELSE IF VP-AMOUNT < WS-MIN                               00010760
                    OR VP-AMOUNT > WS-MAX                               00010770
                   MOVE 'VP0004' TO VP-RESULT                           00010780
               ELSE                                                     00010790
                   MOVE WS-RATE TO VP-RATE                              00010800
               END-IF END-IF END-IF                                     00010810
             WHEN 076                                                   00010820
               MOVE 333 TO WS-MIN                                       00010830
               MOVE 41780 TO WS-MAX                                     00010840
               MOVE 0.1337 TO WS-RATE                                   00010850
               IF VP-STATE NOT = 'A'                                    00010860
                   MOVE 'VP0002' TO VP-RESULT                           00010870
               ELSE IF VP-CHANNEL NOT = 'S'                             00010880
                   MOVE 'VP0003' TO VP-RESULT                           00010890
               ELSE IF VP-AMOUNT < WS-MIN                               00010900
                    OR VP-AMOUNT > WS-MAX                               00010910
                   MOVE 'VP0004' TO VP-RESULT                           00010920
               ELSE                                                     00010930
                   MOVE WS-RATE TO VP-RATE                              00010940
               END-IF END-IF END-IF                                     00010950
             WHEN 077                                                   00010960
               MOVE 340 TO WS-MIN                                       00010970
               MOVE 41824 TO WS-MAX                                     00010980
               MOVE 0.1348 TO WS-RATE                                   00010990
               IF VP-STATE NOT = 'A'                                    00011000
                   MOVE 'VP0002' TO VP-RESULT                           00011010
               ELSE IF VP-CHANNEL NOT = 'T'                             00011020
                   MOVE 'VP0003' TO VP-RESULT                           00011030
               ELSE IF VP-AMOUNT < WS-MIN                               00011040
                    OR VP-AMOUNT > WS-MAX                               00011050
                   MOVE 'VP0004' TO VP-RESULT                           00011060
               ELSE                                                     00011070
                   MOVE WS-RATE TO VP-RATE                              00011080
               END-IF END-IF END-IF                                     00011090
             WHEN 078                                                   00011100
               MOVE 347 TO WS-MIN                                       00011110
               MOVE 41868 TO WS-MAX                                     00011120
               MOVE 0.1359 TO WS-RATE                                   00011130
               IF VP-STATE NOT = 'A'                                    00011140
                   MOVE 'VP0002' TO VP-RESULT                           00011150
               ELSE IF VP-CHANNEL NOT = 'D'                             00011160
                   MOVE 'VP0003' TO VP-RESULT                           00011170
               ELSE IF VP-AMOUNT < WS-MIN                               00011180
                    OR VP-AMOUNT > WS-MAX                               00011190
                   MOVE 'VP0004' TO VP-RESULT                           00011200
               ELSE                                                     00011210
                   MOVE WS-RATE TO VP-RATE                              00011220
               END-IF END-IF END-IF                                     00011230
             WHEN 079                                                   00011240
               MOVE 354 TO WS-MIN                                       00011250
               MOVE 41912 TO WS-MAX                                     00011260
               MOVE 0.1370 TO WS-RATE                                   00011270
               IF VP-STATE NOT = 'A'                                    00011280
                   MOVE 'VP0002' TO VP-RESULT                           00011290
               ELSE IF VP-CHANNEL NOT = 'S'                             00011300
                   MOVE 'VP0003' TO VP-RESULT                           00011310
               ELSE IF VP-AMOUNT < WS-MIN                               00011320
                    OR VP-AMOUNT > WS-MAX                               00011330
                   MOVE 'VP0004' TO VP-RESULT                           00011340
               ELSE                                                     00011350
                   MOVE WS-RATE TO VP-RATE                              00011360
               END-IF END-IF END-IF                                     00011370
             WHEN 080                                                   00011380
               MOVE 361 TO WS-MIN                                       00011390
               MOVE 41956 TO WS-MAX                                     00011400
               MOVE 0.1381 TO WS-RATE                                   00011410
               IF VP-STATE NOT = 'A'                                    00011420
                   MOVE 'VP0002' TO VP-RESULT                           00011430
               ELSE IF VP-CHANNEL NOT = 'T'                             00011440
                   MOVE 'VP0003' TO VP-RESULT                           00011450
               ELSE IF VP-AMOUNT < WS-MIN                               00011460
                    OR VP-AMOUNT > WS-MAX                               00011470
                   MOVE 'VP0004' TO VP-RESULT                           00011480
               ELSE                                                     00011490
                   MOVE WS-RATE TO VP-RATE                              00011500
               END-IF END-IF END-IF                                     00011510
             WHEN 081                                                   00011520
               MOVE 368 TO WS-MIN                                       00011530
               MOVE 42000 TO WS-MAX                                     00011540
               MOVE 0.1392 TO WS-RATE                                   00011550
               IF VP-STATE NOT = 'A'                                    00011560
                   MOVE 'VP0002' TO VP-RESULT                           00011570
               ELSE IF VP-CHANNEL NOT = 'D'                             00011580
                   MOVE 'VP0003' TO VP-RESULT                           00011590
               ELSE IF VP-AMOUNT < WS-MIN                               00011600
                    OR VP-AMOUNT > WS-MAX                               00011610
                   MOVE 'VP0004' TO VP-RESULT                           00011620
               ELSE                                                     00011630
                   MOVE WS-RATE TO VP-RATE                              00011640
               END-IF END-IF END-IF                                     00011650
             WHEN 082                                                   00011660
               MOVE 375 TO WS-MIN                                       00011670
               MOVE 42044 TO WS-MAX                                     00011680
               MOVE 0.1403 TO WS-RATE                                   00011690
               IF VP-STATE NOT = 'A'                                    00011700
                   MOVE 'VP0002' TO VP-RESULT                           00011710
               ELSE IF VP-CHANNEL NOT = 'S'                             00011720
                   MOVE 'VP0003' TO VP-RESULT                           00011730
               ELSE IF VP-AMOUNT < WS-MIN                               00011740
                    OR VP-AMOUNT > WS-MAX                               00011750
                   MOVE 'VP0004' TO VP-RESULT                           00011760
               ELSE                                                     00011770
                   MOVE WS-RATE TO VP-RATE                              00011780
               END-IF END-IF END-IF                                     00011790
             WHEN 083                                                   00011800
               MOVE 382 TO WS-MIN                                       00011810
               MOVE 42088 TO WS-MAX                                     00011820
               MOVE 0.1414 TO WS-RATE                                   00011830
               IF VP-STATE NOT = 'A'                                    00011840
                   MOVE 'VP0002' TO VP-RESULT                           00011850
               ELSE IF VP-CHANNEL NOT = 'T'                             00011860
                   MOVE 'VP0003' TO VP-RESULT                           00011870
               ELSE IF VP-AMOUNT < WS-MIN                               00011880
                    OR VP-AMOUNT > WS-MAX                               00011890
                   MOVE 'VP0004' TO VP-RESULT                           00011900
               ELSE                                                     00011910
                   MOVE WS-RATE TO VP-RATE                              00011920
               END-IF END-IF END-IF                                     00011930
             WHEN 084                                                   00011940
               MOVE 389 TO WS-MIN                                       00011950
               MOVE 42132 TO WS-MAX                                     00011960
               MOVE 0.1425 TO WS-RATE                                   00011970
               IF VP-STATE NOT = 'A'                                    00011980
                   MOVE 'VP0002' TO VP-RESULT                           00011990
               ELSE IF VP-CHANNEL NOT = 'D'                             00012000
                   MOVE 'VP0003' TO VP-RESULT                           00012010
               ELSE IF VP-AMOUNT < WS-MIN                               00012020
                    OR VP-AMOUNT > WS-MAX                               00012030
                   MOVE 'VP0004' TO VP-RESULT                           00012040
               ELSE                                                     00012050
                   MOVE WS-RATE TO VP-RATE                              00012060
               END-IF END-IF END-IF                                     00012070
             WHEN 085                                                   00012080
               MOVE 396 TO WS-MIN                                       00012090
               MOVE 42176 TO WS-MAX                                     00012100
               MOVE 0.1436 TO WS-RATE                                   00012110
               IF VP-STATE NOT = 'A'                                    00012120
                   MOVE 'VP0002' TO VP-RESULT                           00012130
               ELSE IF VP-CHANNEL NOT = 'S'                             00012140
                   MOVE 'VP0003' TO VP-RESULT                           00012150
               ELSE IF VP-AMOUNT < WS-MIN                               00012160
                    OR VP-AMOUNT > WS-MAX                               00012170
                   MOVE 'VP0004' TO VP-RESULT                           00012180
               ELSE                                                     00012190
                   MOVE WS-RATE TO VP-RATE                              00012200
               END-IF END-IF END-IF                                     00012210
             WHEN 086                                                   00012220
               MOVE 403 TO WS-MIN                                       00012230
               MOVE 42220 TO WS-MAX                                     00012240
               MOVE 0.1447 TO WS-RATE                                   00012250
               IF VP-STATE NOT = 'A'                                    00012260
                   MOVE 'VP0002' TO VP-RESULT                           00012270
               ELSE IF VP-CHANNEL NOT = 'T'                             00012280
                   MOVE 'VP0003' TO VP-RESULT                           00012290
               ELSE IF VP-AMOUNT < WS-MIN                               00012300
                    OR VP-AMOUNT > WS-MAX                               00012310
                   MOVE 'VP0004' TO VP-RESULT                           00012320
               ELSE                                                     00012330
                   MOVE WS-RATE TO VP-RATE                              00012340
               END-IF END-IF END-IF                                     00012350
             WHEN 087                                                   00012360
               MOVE 410 TO WS-MIN                                       00012370
               MOVE 42264 TO WS-MAX                                     00012380
               MOVE 0.1458 TO WS-RATE                                   00012390
               IF VP-STATE NOT = 'A'                                    00012400
                   MOVE 'VP0002' TO VP-RESULT                           00012410
               ELSE IF VP-CHANNEL NOT = 'D'                             00012420
                   MOVE 'VP0003' TO VP-RESULT                           00012430
               ELSE IF VP-AMOUNT < WS-MIN                               00012440
                    OR VP-AMOUNT > WS-MAX                               00012450
                   MOVE 'VP0004' TO VP-RESULT                           00012460
               ELSE                                                     00012470
                   MOVE WS-RATE TO VP-RATE                              00012480
               END-IF END-IF END-IF                                     00012490
             WHEN 088                                                   00012500
               MOVE 417 TO WS-MIN                                       00012510
               MOVE 42308 TO WS-MAX                                     00012520
               MOVE 0.1469 TO WS-RATE                                   00012530
               IF VP-STATE NOT = 'A'                                    00012540
                   MOVE 'VP0002' TO VP-RESULT                           00012550
               ELSE IF VP-CHANNEL NOT = 'S'                             00012560
                   MOVE 'VP0003' TO VP-RESULT                           00012570
               ELSE IF VP-AMOUNT < WS-MIN                               00012580
                    OR VP-AMOUNT > WS-MAX                               00012590
                   MOVE 'VP0004' TO VP-RESULT                           00012600
               ELSE                                                     00012610
                   MOVE WS-RATE TO VP-RATE                              00012620
               END-IF END-IF END-IF                                     00012630
             WHEN 089                                                   00012640
               MOVE 424 TO WS-MIN                                       00012650
               MOVE 42352 TO WS-MAX                                     00012660
               MOVE 0.1480 TO WS-RATE                                   00012670
               IF VP-STATE NOT = 'A'                                    00012680
                   MOVE 'VP0002' TO VP-RESULT                           00012690
               ELSE IF VP-CHANNEL NOT = 'T'                             00012700
                   MOVE 'VP0003' TO VP-RESULT                           00012710
               ELSE IF VP-AMOUNT < WS-MIN                               00012720
                    OR VP-AMOUNT > WS-MAX                               00012730
                   MOVE 'VP0004' TO VP-RESULT                           00012740
               ELSE                                                     00012750
                   MOVE WS-RATE TO VP-RATE                              00012760
               END-IF END-IF END-IF                                     00012770
             WHEN 090                                                   00012780
               MOVE 431 TO WS-MIN                                       00012790
               MOVE 42396 TO WS-MAX                                     00012800
               MOVE 0.1491 TO WS-RATE                                   00012810
               IF VP-STATE NOT = 'A'                                    00012820
                   MOVE 'VP0002' TO VP-RESULT                           00012830
               ELSE IF VP-CHANNEL NOT = 'D'                             00012840
                   MOVE 'VP0003' TO VP-RESULT                           00012850
               ELSE IF VP-AMOUNT < WS-MIN                               00012860
                    OR VP-AMOUNT > WS-MAX                               00012870
                   MOVE 'VP0004' TO VP-RESULT                           00012880
               ELSE                                                     00012890
                   MOVE WS-RATE TO VP-RATE                              00012900
               END-IF END-IF END-IF                                     00012910
             WHEN 091                                                   00012920
               MOVE 438 TO WS-MIN                                       00012930
               MOVE 42440 TO WS-MAX                                     00012940
               MOVE 0.1502 TO WS-RATE                                   00012950
               IF VP-STATE NOT = 'A'                                    00012960
                   MOVE 'VP0002' TO VP-RESULT                           00012970
               ELSE IF VP-CHANNEL NOT = 'S'                             00012980
                   MOVE 'VP0003' TO VP-RESULT                           00012990
               ELSE IF VP-AMOUNT < WS-MIN                               00013000
                    OR VP-AMOUNT > WS-MAX                               00013010
                   MOVE 'VP0004' TO VP-RESULT                           00013020
               ELSE                                                     00013030
                   MOVE WS-RATE TO VP-RATE                              00013040
               END-IF END-IF END-IF                                     00013050
             WHEN 092                                                   00013060
               MOVE 445 TO WS-MIN                                       00013070
               MOVE 42484 TO WS-MAX                                     00013080
               MOVE 0.1513 TO WS-RATE                                   00013090
               IF VP-STATE NOT = 'A'                                    00013100
                   MOVE 'VP0002' TO VP-RESULT                           00013110
               ELSE IF VP-CHANNEL NOT = 'T'                             00013120
                   MOVE 'VP0003' TO VP-RESULT                           00013130
               ELSE IF VP-AMOUNT < WS-MIN                               00013140
                    OR VP-AMOUNT > WS-MAX                               00013150
                   MOVE 'VP0004' TO VP-RESULT                           00013160
               ELSE                                                     00013170
                   MOVE WS-RATE TO VP-RATE                              00013180
               END-IF END-IF END-IF                                     00013190
             WHEN 093                                                   00013200
               MOVE 452 TO WS-MIN                                       00013210
               MOVE 42528 TO WS-MAX                                     00013220
               MOVE 0.1524 TO WS-RATE                                   00013230
               IF VP-STATE NOT = 'A'                                    00013240
                   MOVE 'VP0002' TO VP-RESULT                           00013250
               ELSE IF VP-CHANNEL NOT = 'D'                             00013260
                   MOVE 'VP0003' TO VP-RESULT                           00013270
               ELSE IF VP-AMOUNT < WS-MIN                               00013280
                    OR VP-AMOUNT > WS-MAX                               00013290
                   MOVE 'VP0004' TO VP-RESULT                           00013300
               ELSE                                                     00013310
                   MOVE WS-RATE TO VP-RATE                              00013320
               END-IF END-IF END-IF                                     00013330
             WHEN 094                                                   00013340
               MOVE 459 TO WS-MIN                                       00013350
               MOVE 42572 TO WS-MAX                                     00013360
               MOVE 0.1535 TO WS-RATE                                   00013370
               IF VP-STATE NOT = 'A'                                    00013380
                   MOVE 'VP0002' TO VP-RESULT                           00013390
               ELSE IF VP-CHANNEL NOT = 'S'                             00013400
                   MOVE 'VP0003' TO VP-RESULT                           00013410
               ELSE IF VP-AMOUNT < WS-MIN                               00013420
                    OR VP-AMOUNT > WS-MAX                               00013430
                   MOVE 'VP0004' TO VP-RESULT                           00013440
               ELSE                                                     00013450
                   MOVE WS-RATE TO VP-RATE                              00013460
               END-IF END-IF END-IF                                     00013470
             WHEN 095                                                   00013480
               MOVE 466 TO WS-MIN                                       00013490
               MOVE 42616 TO WS-MAX                                     00013500
               MOVE 0.1546 TO WS-RATE                                   00013510
               IF VP-STATE NOT = 'A'                                    00013520
                   MOVE 'VP0002' TO VP-RESULT                           00013530
               ELSE IF VP-CHANNEL NOT = 'T'                             00013540
                   MOVE 'VP0003' TO VP-RESULT                           00013550
               ELSE IF VP-AMOUNT < WS-MIN                               00013560
                    OR VP-AMOUNT > WS-MAX                               00013570
                   MOVE 'VP0004' TO VP-RESULT                           00013580
               ELSE                                                     00013590
                   MOVE WS-RATE TO VP-RATE                              00013600
               END-IF END-IF END-IF                                     00013610
             WHEN 096                                                   00013620
               MOVE 473 TO WS-MIN                                       00013630
               MOVE 42660 TO WS-MAX                                     00013640
               MOVE 0.1557 TO WS-RATE                                   00013650
               IF VP-STATE NOT = 'A'                                    00013660
                   MOVE 'VP0002' TO VP-RESULT                           00013670
               ELSE IF VP-CHANNEL NOT = 'D'                             00013680
                   MOVE 'VP0003' TO VP-RESULT                           00013690
               ELSE IF VP-AMOUNT < WS-MIN                               00013700
                    OR VP-AMOUNT > WS-MAX                               00013710
                   MOVE 'VP0004' TO VP-RESULT                           00013720
               ELSE                                                     00013730
                   MOVE WS-RATE TO VP-RATE                              00013740
               END-IF END-IF END-IF                                     00013750
             WHEN 097                                                   00013760
               MOVE 480 TO WS-MIN                                       00013770
               MOVE 42704 TO WS-MAX                                     00013780
               MOVE 0.1568 TO WS-RATE                                   00013790
               IF VP-STATE NOT = 'A'                                    00013800
                   MOVE 'VP0002' TO VP-RESULT                           00013810
               ELSE IF VP-CHANNEL NOT = 'S'                             00013820
                   MOVE 'VP0003' TO VP-RESULT                           00013830
               ELSE IF VP-AMOUNT < WS-MIN                               00013840
                    OR VP-AMOUNT > WS-MAX                               00013850
                   MOVE 'VP0004' TO VP-RESULT                           00013860
               ELSE                                                     00013870
                   MOVE WS-RATE TO VP-RATE                              00013880
               END-IF END-IF END-IF                                     00013890
             WHEN 098                                                   00013900
               MOVE 487 TO WS-MIN                                       00013910
               MOVE 42748 TO WS-MAX                                     00013920
               MOVE 0.1579 TO WS-RATE                                   00013930
               IF VP-STATE NOT = 'A'                                    00013940
                   MOVE 'VP0002' TO VP-RESULT                           00013950
               ELSE IF VP-CHANNEL NOT = 'T'                             00013960
                   MOVE 'VP0003' TO VP-RESULT                           00013970
               ELSE IF VP-AMOUNT < WS-MIN                               00013980
                    OR VP-AMOUNT > WS-MAX                               00013990
                   MOVE 'VP0004' TO VP-RESULT                           00014000
               ELSE                                                     00014010
                   MOVE WS-RATE TO VP-RATE                              00014020
               END-IF END-IF END-IF                                     00014030
             WHEN 099                                                   00014040
               MOVE 494 TO WS-MIN                                       00014050
               MOVE 42792 TO WS-MAX                                     00014060
               MOVE 0.1590 TO WS-RATE                                   00014070
               IF VP-STATE NOT = 'A'                                    00014080
                   MOVE 'VP0002' TO VP-RESULT                           00014090
               ELSE IF VP-CHANNEL NOT = 'D'                             00014100
                   MOVE 'VP0003' TO VP-RESULT                           00014110
               ELSE IF VP-AMOUNT < WS-MIN                               00014120
                    OR VP-AMOUNT > WS-MAX                               00014130
                   MOVE 'VP0004' TO VP-RESULT                           00014140
               ELSE                                                     00014150
                   MOVE WS-RATE TO VP-RATE                              00014160
               END-IF END-IF END-IF                                     00014170
             WHEN 100                                                   00014180
               MOVE 501 TO WS-MIN                                       00014190
               MOVE 42836 TO WS-MAX                                     00014200
               MOVE 0.1601 TO WS-RATE                                   00014210
               IF VP-STATE NOT = 'A'                                    00014220
                   MOVE 'VP0002' TO VP-RESULT                           00014230
               ELSE IF VP-CHANNEL NOT = 'S'                             00014240
                   MOVE 'VP0003' TO VP-RESULT                           00014250
               ELSE IF VP-AMOUNT < WS-MIN                               00014260
                    OR VP-AMOUNT > WS-MAX                               00014270
                   MOVE 'VP0004' TO VP-RESULT                           00014280
               ELSE                                                     00014290
                   MOVE WS-RATE TO VP-RATE                              00014300
               END-IF END-IF END-IF                                     00014310
             WHEN 101                                                   00014320
               MOVE 508 TO WS-MIN                                       00014330
               MOVE 42880 TO WS-MAX                                     00014340
               MOVE 0.1612 TO WS-RATE                                   00014350
               IF VP-STATE NOT = 'A'                                    00014360
                   MOVE 'VP0002' TO VP-RESULT                           00014370
               ELSE IF VP-CHANNEL NOT = 'T'                             00014380
                   MOVE 'VP0003' TO VP-RESULT                           00014390
               ELSE IF VP-AMOUNT < WS-MIN                               00014400
                    OR VP-AMOUNT > WS-MAX                               00014410
                   MOVE 'VP0004' TO VP-RESULT                           00014420
               ELSE                                                     00014430
                   MOVE WS-RATE TO VP-RATE                              00014440
               END-IF END-IF END-IF                                     00014450
             WHEN 102                                                   00014460
               MOVE 515 TO WS-MIN                                       00014470
               MOVE 42924 TO WS-MAX                                     00014480
               MOVE 0.1623 TO WS-RATE                                   00014490
               IF VP-STATE NOT = 'A'                                    00014500
                   MOVE 'VP0002' TO VP-RESULT                           00014510
               ELSE IF VP-CHANNEL NOT = 'D'                             00014520
                   MOVE 'VP0003' TO VP-RESULT                           00014530
               ELSE IF VP-AMOUNT < WS-MIN                               00014540
                    OR VP-AMOUNT > WS-MAX                               00014550
                   MOVE 'VP0004' TO VP-RESULT                           00014560
               ELSE                                                     00014570
                   MOVE WS-RATE TO VP-RATE                              00014580
               END-IF END-IF END-IF                                     00014590
             WHEN 103                                                   00014600
               MOVE 522 TO WS-MIN                                       00014610
               MOVE 42968 TO WS-MAX                                     00014620
               MOVE 0.1634 TO WS-RATE                                   00014630
               IF VP-STATE NOT = 'A'                                    00014640
                   MOVE 'VP0002' TO VP-RESULT                           00014650
               ELSE IF VP-CHANNEL NOT = 'S'                             00014660
                   MOVE 'VP0003' TO VP-RESULT                           00014670
               ELSE IF VP-AMOUNT < WS-MIN                               00014680
                    OR VP-AMOUNT > WS-MAX                               00014690
                   MOVE 'VP0004' TO VP-RESULT                           00014700
               ELSE                                                     00014710
                   MOVE WS-RATE TO VP-RATE                              00014720
               END-IF END-IF END-IF                                     00014730
             WHEN 104                                                   00014740
               MOVE 529 TO WS-MIN                                       00014750
               MOVE 43012 TO WS-MAX                                     00014760
               MOVE 0.1645 TO WS-RATE                                   00014770
               IF VP-STATE NOT = 'A'                                    00014780
                   MOVE 'VP0002' TO VP-RESULT                           00014790
               ELSE IF VP-CHANNEL NOT = 'T'                             00014800
                   MOVE 'VP0003' TO VP-RESULT                           00014810
               ELSE IF VP-AMOUNT < WS-MIN                               00014820
                    OR VP-AMOUNT > WS-MAX                               00014830
                   MOVE 'VP0004' TO VP-RESULT                           00014840
               ELSE                                                     00014850
                   MOVE WS-RATE TO VP-RATE                              00014860
               END-IF END-IF END-IF                                     00014870
             WHEN 105                                                   00014880
               MOVE 536 TO WS-MIN                                       00014890
               MOVE 43056 TO WS-MAX                                     00014900
               MOVE 0.1656 TO WS-RATE                                   00014910
               IF VP-STATE NOT = 'A'                                    00014920
                   MOVE 'VP0002' TO VP-RESULT                           00014930
               ELSE IF VP-CHANNEL NOT = 'D'                             00014940
                   MOVE 'VP0003' TO VP-RESULT                           00014950
               ELSE IF VP-AMOUNT < WS-MIN                               00014960
                    OR VP-AMOUNT > WS-MAX                               00014970
                   MOVE 'VP0004' TO VP-RESULT                           00014980
               ELSE                                                     00014990
                   MOVE WS-RATE TO VP-RATE                              00015000
               END-IF END-IF END-IF                                     00015010
             WHEN OTHER                                                 00015020
               MOVE 'VP0006' TO VP-RESULT                               00015030
           END-EVALUATE.                                                00015040
