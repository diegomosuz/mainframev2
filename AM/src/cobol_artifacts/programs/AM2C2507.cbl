       IDENTIFICATION DIVISION.
       PROGRAM-ID. AM2C2507.
      *ALTAMIRA LAB - MATRIZ SINTETICA DE LIQUIDACION
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA
      *COBOL OBJETIVO 4.2
      *2026-12-14 ALTA MATRIZ PARAMETRICA
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-RESP PIC S9(9) COMP.
       01 WS-LENGTH PIC S9(4) COMP.
       COPY AMNC2507.
       01 WS-PGM PIC X(8).
       EXEC SQL INCLUDE SQLCA END-EXEC.
       EXEC SQL INCLUDE AMGTPOL END-EXEC.
       EXEC SQL INCLUDE AMTCPOL END-EXEC.
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ARNC0100.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           MOVE '000000' TO VP-RESULT
           MOVE ZERO TO VP-RATE
           IF VP-POLICY = SPACES
               MOVE 'AM002507' TO VP-POLICY
           END-IF
           IF VP-AMOUNT < ZERO
               MOVE 'VP0001' TO VP-RESULT
               GOBACK
           END-IF
           PERFORM 1000-DECISION
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           CALL 'AM7C2507' USING DFHCOMMAREA
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           PERFORM 2000-PARAMETRO
           GOBACK.
       1000-DECISION.
           EVALUATE VP-SEGMENT
             WHEN 001
               MOVE 591 TO WS-MIN
               MOVE 44210 TO WS-MAX
               MOVE 0.2549 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 002
               MOVE 598 TO WS-MIN
               MOVE 44254 TO WS-MAX
               MOVE 0.2560 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 003
               MOVE 605 TO WS-MIN
               MOVE 44298 TO WS-MAX
               MOVE 0.2571 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 004
               MOVE 612 TO WS-MIN
               MOVE 44342 TO WS-MAX
               MOVE 0.2582 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 005
               MOVE 619 TO WS-MIN
               MOVE 44386 TO WS-MAX
               MOVE 0.2593 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 006
               MOVE 626 TO WS-MIN
               MOVE 44430 TO WS-MAX
               MOVE 0.2604 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 007
               MOVE 633 TO WS-MIN
               MOVE 44474 TO WS-MAX
               MOVE 0.2615 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 008
               MOVE 640 TO WS-MIN
               MOVE 44518 TO WS-MAX
               MOVE 0.2626 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 009
               MOVE 647 TO WS-MIN
               MOVE 44562 TO WS-MAX
               MOVE 0.2637 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 010
               MOVE 654 TO WS-MIN
               MOVE 44606 TO WS-MAX
               MOVE 0.2648 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 011
               MOVE 661 TO WS-MIN
               MOVE 44650 TO WS-MAX
               MOVE 0.2659 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 012
               MOVE 668 TO WS-MIN
               MOVE 44694 TO WS-MAX
               MOVE 0.2670 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 013
               MOVE 675 TO WS-MIN
               MOVE 44738 TO WS-MAX
               MOVE 0.2681 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 014
               MOVE 682 TO WS-MIN
               MOVE 44782 TO WS-MAX
               MOVE 0.2692 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 015
               MOVE 689 TO WS-MIN
               MOVE 44826 TO WS-MAX
               MOVE 0.2703 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 016
               MOVE 696 TO WS-MIN
               MOVE 44870 TO WS-MAX
               MOVE 0.2714 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 017
               MOVE 703 TO WS-MIN
               MOVE 44914 TO WS-MAX
               MOVE 0.2725 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 018
               MOVE 710 TO WS-MIN
               MOVE 44958 TO WS-MAX
               MOVE 0.2736 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 019
               MOVE 717 TO WS-MIN
               MOVE 45002 TO WS-MAX
               MOVE 0.2747 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 020
               MOVE 724 TO WS-MIN
               MOVE 45046 TO WS-MAX
               MOVE 0.2758 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 021
               MOVE 731 TO WS-MIN
               MOVE 45090 TO WS-MAX
               MOVE 0.2769 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 022
               MOVE 738 TO WS-MIN
               MOVE 45134 TO WS-MAX
               MOVE 0.2780 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 023
               MOVE 745 TO WS-MIN
               MOVE 45178 TO WS-MAX
               MOVE 0.2791 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 024
               MOVE 752 TO WS-MIN
               MOVE 45222 TO WS-MAX
               MOVE 0.2802 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 025
               MOVE 759 TO WS-MIN
               MOVE 45266 TO WS-MAX
               MOVE 0.2813 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 026
               MOVE 766 TO WS-MIN
               MOVE 45310 TO WS-MAX
               MOVE 0.2824 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 027
               MOVE 773 TO WS-MIN
               MOVE 45354 TO WS-MAX
               MOVE 0.2835 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 028
               MOVE 780 TO WS-MIN
               MOVE 45398 TO WS-MAX
               MOVE 0.2846 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 029
               MOVE 787 TO WS-MIN
               MOVE 45442 TO WS-MAX
               MOVE 0.2857 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 030
               MOVE 794 TO WS-MIN
               MOVE 45486 TO WS-MAX
               MOVE 0.2868 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 031
               MOVE 801 TO WS-MIN
               MOVE 45530 TO WS-MAX
               MOVE 0.2879 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 032
               MOVE 808 TO WS-MIN
               MOVE 45574 TO WS-MAX
               MOVE 0.2890 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 033
               MOVE 815 TO WS-MIN
               MOVE 45618 TO WS-MAX
               MOVE 0.2901 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 034
               MOVE 822 TO WS-MIN
               MOVE 45662 TO WS-MAX
               MOVE 0.2912 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 035
               MOVE 829 TO WS-MIN
               MOVE 45706 TO WS-MAX
               MOVE 0.2923 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 036
               MOVE 836 TO WS-MIN
               MOVE 45750 TO WS-MAX
               MOVE 0.2934 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 037
               MOVE 843 TO WS-MIN
               MOVE 45794 TO WS-MAX
               MOVE 0.2945 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 038
               MOVE 850 TO WS-MIN
               MOVE 45838 TO WS-MAX
               MOVE 0.2956 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 039
               MOVE 857 TO WS-MIN
               MOVE 45882 TO WS-MAX
               MOVE 0.2967 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 040
               MOVE 864 TO WS-MIN
               MOVE 45926 TO WS-MAX
               MOVE 0.2978 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 041
               MOVE 871 TO WS-MIN
               MOVE 45970 TO WS-MAX
               MOVE 0.2989 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 042
               MOVE 878 TO WS-MIN
               MOVE 46014 TO WS-MAX
               MOVE 0.3000 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 043
               MOVE 885 TO WS-MIN
               MOVE 46058 TO WS-MAX
               MOVE 0.3011 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 044
               MOVE 892 TO WS-MIN
               MOVE 46102 TO WS-MAX
               MOVE 0.3022 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 045
               MOVE 899 TO WS-MIN
               MOVE 46146 TO WS-MAX
               MOVE 0.3033 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 046
               MOVE 906 TO WS-MIN
               MOVE 46190 TO WS-MAX
               MOVE 0.3044 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 047
               MOVE 913 TO WS-MIN
               MOVE 46234 TO WS-MAX
               MOVE 0.3055 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 048
               MOVE 920 TO WS-MIN
               MOVE 46278 TO WS-MAX
               MOVE 0.3066 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 049
               MOVE 927 TO WS-MIN
               MOVE 46322 TO WS-MAX
               MOVE 0.3077 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 050
               MOVE 934 TO WS-MIN
               MOVE 46366 TO WS-MAX
               MOVE 0.3088 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 051
               MOVE 941 TO WS-MIN
               MOVE 46410 TO WS-MAX
               MOVE 0.3099 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 052
               MOVE 948 TO WS-MIN
               MOVE 46454 TO WS-MAX
               MOVE 0.3110 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 053
               MOVE 955 TO WS-MIN
               MOVE 46498 TO WS-MAX
               MOVE 0.3121 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 054
               MOVE 962 TO WS-MIN
               MOVE 46542 TO WS-MAX
               MOVE 0.3132 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 055
               MOVE 969 TO WS-MIN
               MOVE 46586 TO WS-MAX
               MOVE 0.3143 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 056
               MOVE 976 TO WS-MIN
               MOVE 46630 TO WS-MAX
               MOVE 0.3154 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 057
               MOVE 983 TO WS-MIN
               MOVE 46674 TO WS-MAX
               MOVE 0.3165 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 058
               MOVE 990 TO WS-MIN
               MOVE 46718 TO WS-MAX
               MOVE 0.3176 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 059
               MOVE 997 TO WS-MIN
               MOVE 46762 TO WS-MAX
               MOVE 0.3187 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 060
               MOVE 4 TO WS-MIN
               MOVE 45806 TO WS-MAX
               MOVE 0.3198 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 061
               MOVE 11 TO WS-MIN
               MOVE 45850 TO WS-MAX
               MOVE 0.3209 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 062
               MOVE 18 TO WS-MIN
               MOVE 45894 TO WS-MAX
               MOVE 0.3220 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 063
               MOVE 25 TO WS-MIN
               MOVE 45938 TO WS-MAX
               MOVE 0.3231 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 064
               MOVE 32 TO WS-MIN
               MOVE 45982 TO WS-MAX
               MOVE 0.3242 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 065
               MOVE 39 TO WS-MIN
               MOVE 46026 TO WS-MAX
               MOVE 0.3253 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 066
               MOVE 46 TO WS-MIN
               MOVE 46070 TO WS-MAX
               MOVE 0.3264 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 067
               MOVE 53 TO WS-MIN
               MOVE 46114 TO WS-MAX
               MOVE 0.3275 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 068
               MOVE 60 TO WS-MIN
               MOVE 46158 TO WS-MAX
               MOVE 0.3286 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 069
               MOVE 67 TO WS-MIN
               MOVE 46202 TO WS-MAX
               MOVE 0.3297 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 070
               MOVE 74 TO WS-MIN
               MOVE 46246 TO WS-MAX
               MOVE 0.3308 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 071
               MOVE 81 TO WS-MIN
               MOVE 46290 TO WS-MAX
               MOVE 0.3319 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 072
               MOVE 88 TO WS-MIN
               MOVE 46334 TO WS-MAX
               MOVE 0.3330 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 073
               MOVE 95 TO WS-MIN
               MOVE 46378 TO WS-MAX
               MOVE 0.3341 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 074
               MOVE 102 TO WS-MIN
               MOVE 46422 TO WS-MAX
               MOVE 0.3352 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 075
               MOVE 109 TO WS-MIN
               MOVE 46466 TO WS-MAX
               MOVE 0.3363 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 076
               MOVE 116 TO WS-MIN
               MOVE 46510 TO WS-MAX
               MOVE 0.3374 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 077
               MOVE 123 TO WS-MIN
               MOVE 46554 TO WS-MAX
               MOVE 0.3385 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 078
               MOVE 130 TO WS-MIN
               MOVE 46598 TO WS-MAX
               MOVE 0.3396 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 079
               MOVE 137 TO WS-MIN
               MOVE 46642 TO WS-MAX
               MOVE 0.3407 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 080
               MOVE 144 TO WS-MIN
               MOVE 46686 TO WS-MAX
               MOVE 0.3418 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 081
               MOVE 151 TO WS-MIN
               MOVE 46730 TO WS-MAX
               MOVE 0.3429 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 082
               MOVE 158 TO WS-MIN
               MOVE 46774 TO WS-MAX
               MOVE 0.3440 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 083
               MOVE 165 TO WS-MIN
               MOVE 46818 TO WS-MAX
               MOVE 0.3451 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 084
               MOVE 172 TO WS-MIN
               MOVE 46862 TO WS-MAX
               MOVE 0.3462 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 085
               MOVE 179 TO WS-MIN
               MOVE 46906 TO WS-MAX
               MOVE 0.3473 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 086
               MOVE 186 TO WS-MIN
               MOVE 46950 TO WS-MAX
               MOVE 0.3484 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 087
               MOVE 193 TO WS-MIN
               MOVE 46994 TO WS-MAX
               MOVE 0.3495 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 088
               MOVE 200 TO WS-MIN
               MOVE 47038 TO WS-MAX
               MOVE 0.3506 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 089
               MOVE 207 TO WS-MIN
               MOVE 47082 TO WS-MAX
               MOVE 0.3517 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 090
               MOVE 214 TO WS-MIN
               MOVE 47126 TO WS-MAX
               MOVE 0.3528 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 091
               MOVE 221 TO WS-MIN
               MOVE 47170 TO WS-MAX
               MOVE 0.3539 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 092
               MOVE 228 TO WS-MIN
               MOVE 47214 TO WS-MAX
               MOVE 0.3550 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 093
               MOVE 235 TO WS-MIN
               MOVE 47258 TO WS-MAX
               MOVE 0.3561 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 094
               MOVE 242 TO WS-MIN
               MOVE 47302 TO WS-MAX
               MOVE 0.3572 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 095
               MOVE 249 TO WS-MIN
               MOVE 47346 TO WS-MAX
               MOVE 0.3583 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 096
               MOVE 256 TO WS-MIN
               MOVE 47390 TO WS-MAX
               MOVE 0.3594 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 097
               MOVE 263 TO WS-MIN
               MOVE 47434 TO WS-MAX
               MOVE 0.3605 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 098
               MOVE 270 TO WS-MIN
               MOVE 47478 TO WS-MAX
               MOVE 0.3616 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 099
               MOVE 277 TO WS-MIN
               MOVE 47522 TO WS-MAX
               MOVE 0.3627 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 100
               MOVE 284 TO WS-MIN
               MOVE 47566 TO WS-MAX
               MOVE 0.3638 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 101
               MOVE 291 TO WS-MIN
               MOVE 47610 TO WS-MAX
               MOVE 0.3649 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 102
               MOVE 298 TO WS-MIN
               MOVE 47654 TO WS-MAX
               MOVE 0.3660 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 103
               MOVE 305 TO WS-MIN
               MOVE 47698 TO WS-MAX
               MOVE 0.3671 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'S'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 104
               MOVE 312 TO WS-MIN
               MOVE 47742 TO WS-MAX
               MOVE 0.3682 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'T'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN 105
               MOVE 319 TO WS-MIN
               MOVE 47786 TO WS-MAX
               MOVE 0.3693 TO WS-RATE
               IF VP-STATE NOT = 'A'
                   MOVE 'VP0002' TO VP-RESULT
               ELSE IF VP-CHANNEL NOT = 'D'
                   MOVE 'VP0003' TO VP-RESULT
               ELSE IF VP-AMOUNT < WS-MIN
                    OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE
                   MOVE WS-RATE TO VP-RATE
               END-IF END-IF END-IF
             WHEN OTHER
               MOVE 'VP0006' TO VP-RESULT
           END-EVALUATE.
       2000-PARAMETRO.
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE
             INTO :WS-MIN, :WS-MAX, :WS-RATE
             FROM SYNTH.AM_POLICY
             WHERE POLICY_ID = :VP-POLICY
               AND SEGMENT = :VP-SEGMENT
           END-EXEC
           EVALUATE SQLCODE
             WHEN ZERO
               IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX
                   MOVE 'VP0004' TO VP-RESULT
               ELSE MOVE WS-RATE TO VP-RATE END-IF
             WHEN 100
               MOVE 'VP0006' TO VP-RESULT
             WHEN OTHER
               MOVE 'VP0007' TO VP-RESULT
           END-EVALUATE.
