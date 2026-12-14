       IDENTIFICATION DIVISION.
       PROGRAM-ID. BA4C2585.
      *ALTAMIRA LAB - MATRIZ SINTETICA DE CONCILIACION
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA
      *COBOL OBJETIVO 4.2
      *2026-12-14 ALTA MATRIZ PARAMETRICA
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-RESP PIC S9(9) COMP.
       01 WS-LENGTH PIC S9(4) COMP.
       COPY BANC2585.
       01 WS-PGM PIC X(8).
       EXEC SQL INCLUDE SQLCA END-EXEC.
       EXEC SQL INCLUDE BAGTPOL END-EXEC.
       EXEC SQL INCLUDE BATCPOL END-EXEC.
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ARNC0100.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           MOVE '000000' TO VP-RESULT
           MOVE ZERO TO VP-RATE
           IF VP-POLICY = SPACES
               MOVE 'BA002585' TO VP-POLICY
           END-IF
           IF VP-AMOUNT < ZERO
               MOVE 'VP0001' TO VP-RESULT
               GOBACK
           END-IF
           PERFORM 1000-DECISION
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           CALL 'BA9C2585' USING DFHCOMMAREA
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           PERFORM 2000-PARAMETRO
           GOBACK.
       1000-DECISION.
           EVALUATE VP-SEGMENT
             WHEN 001
               MOVE 605 TO WS-MIN
               MOVE 45550 TO WS-MAX
               MOVE 0.3095 TO WS-RATE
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
               MOVE 612 TO WS-MIN
               MOVE 45594 TO WS-MAX
               MOVE 0.3106 TO WS-RATE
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
               MOVE 619 TO WS-MIN
               MOVE 45638 TO WS-MAX
               MOVE 0.3117 TO WS-RATE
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
               MOVE 626 TO WS-MIN
               MOVE 45682 TO WS-MAX
               MOVE 0.3128 TO WS-RATE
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
               MOVE 633 TO WS-MIN
               MOVE 45726 TO WS-MAX
               MOVE 0.3139 TO WS-RATE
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
               MOVE 640 TO WS-MIN
               MOVE 45770 TO WS-MAX
               MOVE 0.3150 TO WS-RATE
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
               MOVE 647 TO WS-MIN
               MOVE 45814 TO WS-MAX
               MOVE 0.3161 TO WS-RATE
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
               MOVE 654 TO WS-MIN
               MOVE 45858 TO WS-MAX
               MOVE 0.3172 TO WS-RATE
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
               MOVE 661 TO WS-MIN
               MOVE 45902 TO WS-MAX
               MOVE 0.3183 TO WS-RATE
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
               MOVE 668 TO WS-MIN
               MOVE 45946 TO WS-MAX
               MOVE 0.3194 TO WS-RATE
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
               MOVE 675 TO WS-MIN
               MOVE 45990 TO WS-MAX
               MOVE 0.3205 TO WS-RATE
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
               MOVE 682 TO WS-MIN
               MOVE 46034 TO WS-MAX
               MOVE 0.3216 TO WS-RATE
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
               MOVE 689 TO WS-MIN
               MOVE 46078 TO WS-MAX
               MOVE 0.3227 TO WS-RATE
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
               MOVE 696 TO WS-MIN
               MOVE 46122 TO WS-MAX
               MOVE 0.3238 TO WS-RATE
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
               MOVE 703 TO WS-MIN
               MOVE 46166 TO WS-MAX
               MOVE 0.3249 TO WS-RATE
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
               MOVE 710 TO WS-MIN
               MOVE 46210 TO WS-MAX
               MOVE 0.3260 TO WS-RATE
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
               MOVE 717 TO WS-MIN
               MOVE 46254 TO WS-MAX
               MOVE 0.3271 TO WS-RATE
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
               MOVE 724 TO WS-MIN
               MOVE 46298 TO WS-MAX
               MOVE 0.3282 TO WS-RATE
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
               MOVE 731 TO WS-MIN
               MOVE 46342 TO WS-MAX
               MOVE 0.3293 TO WS-RATE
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
               MOVE 738 TO WS-MIN
               MOVE 46386 TO WS-MAX
               MOVE 0.3304 TO WS-RATE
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
               MOVE 745 TO WS-MIN
               MOVE 46430 TO WS-MAX
               MOVE 0.3315 TO WS-RATE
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
               MOVE 752 TO WS-MIN
               MOVE 46474 TO WS-MAX
               MOVE 0.3326 TO WS-RATE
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
               MOVE 759 TO WS-MIN
               MOVE 46518 TO WS-MAX
               MOVE 0.3337 TO WS-RATE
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
               MOVE 766 TO WS-MIN
               MOVE 46562 TO WS-MAX
               MOVE 0.3348 TO WS-RATE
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
               MOVE 773 TO WS-MIN
               MOVE 46606 TO WS-MAX
               MOVE 0.3359 TO WS-RATE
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
               MOVE 780 TO WS-MIN
               MOVE 46650 TO WS-MAX
               MOVE 0.3370 TO WS-RATE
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
               MOVE 787 TO WS-MIN
               MOVE 46694 TO WS-MAX
               MOVE 0.3381 TO WS-RATE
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
               MOVE 794 TO WS-MIN
               MOVE 46738 TO WS-MAX
               MOVE 0.3392 TO WS-RATE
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
               MOVE 801 TO WS-MIN
               MOVE 46782 TO WS-MAX
               MOVE 0.3403 TO WS-RATE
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
               MOVE 808 TO WS-MIN
               MOVE 46826 TO WS-MAX
               MOVE 0.3414 TO WS-RATE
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
               MOVE 815 TO WS-MIN
               MOVE 46870 TO WS-MAX
               MOVE 0.3425 TO WS-RATE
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
               MOVE 822 TO WS-MIN
               MOVE 46914 TO WS-MAX
               MOVE 0.3436 TO WS-RATE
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
               MOVE 829 TO WS-MIN
               MOVE 46958 TO WS-MAX
               MOVE 0.3447 TO WS-RATE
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
               MOVE 836 TO WS-MIN
               MOVE 47002 TO WS-MAX
               MOVE 0.3458 TO WS-RATE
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
               MOVE 843 TO WS-MIN
               MOVE 47046 TO WS-MAX
               MOVE 0.3469 TO WS-RATE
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
               MOVE 850 TO WS-MIN
               MOVE 47090 TO WS-MAX
               MOVE 0.3480 TO WS-RATE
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
               MOVE 857 TO WS-MIN
               MOVE 47134 TO WS-MAX
               MOVE 0.3491 TO WS-RATE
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
               MOVE 864 TO WS-MIN
               MOVE 47178 TO WS-MAX
               MOVE 0.3502 TO WS-RATE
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
               MOVE 871 TO WS-MIN
               MOVE 47222 TO WS-MAX
               MOVE 0.3513 TO WS-RATE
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
               MOVE 878 TO WS-MIN
               MOVE 47266 TO WS-MAX
               MOVE 0.3524 TO WS-RATE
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
               MOVE 885 TO WS-MIN
               MOVE 47310 TO WS-MAX
               MOVE 0.3535 TO WS-RATE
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
               MOVE 892 TO WS-MIN
               MOVE 47354 TO WS-MAX
               MOVE 0.3546 TO WS-RATE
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
               MOVE 899 TO WS-MIN
               MOVE 47398 TO WS-MAX
               MOVE 0.3557 TO WS-RATE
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
               MOVE 906 TO WS-MIN
               MOVE 47442 TO WS-MAX
               MOVE 0.3568 TO WS-RATE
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
               MOVE 913 TO WS-MIN
               MOVE 47486 TO WS-MAX
               MOVE 0.3579 TO WS-RATE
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
               MOVE 920 TO WS-MIN
               MOVE 47530 TO WS-MAX
               MOVE 0.3590 TO WS-RATE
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
               MOVE 927 TO WS-MIN
               MOVE 47574 TO WS-MAX
               MOVE 0.3601 TO WS-RATE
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
               MOVE 934 TO WS-MIN
               MOVE 47618 TO WS-MAX
               MOVE 0.3612 TO WS-RATE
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
               MOVE 941 TO WS-MIN
               MOVE 47662 TO WS-MAX
               MOVE 0.3623 TO WS-RATE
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
               MOVE 948 TO WS-MIN
               MOVE 47706 TO WS-MAX
               MOVE 0.3634 TO WS-RATE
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
               MOVE 955 TO WS-MIN
               MOVE 47750 TO WS-MAX
               MOVE 0.3645 TO WS-RATE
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
               MOVE 962 TO WS-MIN
               MOVE 47794 TO WS-MAX
               MOVE 0.3656 TO WS-RATE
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
               MOVE 969 TO WS-MIN
               MOVE 47838 TO WS-MAX
               MOVE 0.3667 TO WS-RATE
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
               MOVE 976 TO WS-MIN
               MOVE 47882 TO WS-MAX
               MOVE 0.3678 TO WS-RATE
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
               MOVE 983 TO WS-MIN
               MOVE 47926 TO WS-MAX
               MOVE 0.3689 TO WS-RATE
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
               MOVE 990 TO WS-MIN
               MOVE 47970 TO WS-MAX
               MOVE 0.3700 TO WS-RATE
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
               MOVE 997 TO WS-MIN
               MOVE 48014 TO WS-MAX
               MOVE 0.3711 TO WS-RATE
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
               MOVE 4 TO WS-MIN
               MOVE 47058 TO WS-MAX
               MOVE 0.3722 TO WS-RATE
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
               MOVE 11 TO WS-MIN
               MOVE 47102 TO WS-MAX
               MOVE 0.3733 TO WS-RATE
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
               MOVE 18 TO WS-MIN
               MOVE 47146 TO WS-MAX
               MOVE 0.3744 TO WS-RATE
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
               MOVE 25 TO WS-MIN
               MOVE 47190 TO WS-MAX
               MOVE 0.3755 TO WS-RATE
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
               MOVE 32 TO WS-MIN
               MOVE 47234 TO WS-MAX
               MOVE 0.3766 TO WS-RATE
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
               MOVE 39 TO WS-MIN
               MOVE 47278 TO WS-MAX
               MOVE 0.3777 TO WS-RATE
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
               MOVE 46 TO WS-MIN
               MOVE 47322 TO WS-MAX
               MOVE 0.3788 TO WS-RATE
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
               MOVE 53 TO WS-MIN
               MOVE 47366 TO WS-MAX
               MOVE 0.3799 TO WS-RATE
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
               MOVE 60 TO WS-MIN
               MOVE 47410 TO WS-MAX
               MOVE 0.3810 TO WS-RATE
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
               MOVE 67 TO WS-MIN
               MOVE 47454 TO WS-MAX
               MOVE 0.3821 TO WS-RATE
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
               MOVE 74 TO WS-MIN
               MOVE 47498 TO WS-MAX
               MOVE 0.3832 TO WS-RATE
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
               MOVE 81 TO WS-MIN
               MOVE 47542 TO WS-MAX
               MOVE 0.3843 TO WS-RATE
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
               MOVE 88 TO WS-MIN
               MOVE 47586 TO WS-MAX
               MOVE 0.3854 TO WS-RATE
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
               MOVE 95 TO WS-MIN
               MOVE 47630 TO WS-MAX
               MOVE 0.3865 TO WS-RATE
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
               MOVE 102 TO WS-MIN
               MOVE 47674 TO WS-MAX
               MOVE 0.3876 TO WS-RATE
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
               MOVE 109 TO WS-MIN
               MOVE 47718 TO WS-MAX
               MOVE 0.3887 TO WS-RATE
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
               MOVE 116 TO WS-MIN
               MOVE 47762 TO WS-MAX
               MOVE 0.3898 TO WS-RATE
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
               MOVE 123 TO WS-MIN
               MOVE 47806 TO WS-MAX
               MOVE 0.3909 TO WS-RATE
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
               MOVE 130 TO WS-MIN
               MOVE 47850 TO WS-MAX
               MOVE 0.3920 TO WS-RATE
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
               MOVE 137 TO WS-MIN
               MOVE 47894 TO WS-MAX
               MOVE 0.3931 TO WS-RATE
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
               MOVE 144 TO WS-MIN
               MOVE 47938 TO WS-MAX
               MOVE 0.3942 TO WS-RATE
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
               MOVE 151 TO WS-MIN
               MOVE 47982 TO WS-MAX
               MOVE 0.3953 TO WS-RATE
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
               MOVE 158 TO WS-MIN
               MOVE 48026 TO WS-MAX
               MOVE 0.3964 TO WS-RATE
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
               MOVE 165 TO WS-MIN
               MOVE 48070 TO WS-MAX
               MOVE 0.3975 TO WS-RATE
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
               MOVE 172 TO WS-MIN
               MOVE 48114 TO WS-MAX
               MOVE 0.3986 TO WS-RATE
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
               MOVE 179 TO WS-MIN
               MOVE 48158 TO WS-MAX
               MOVE 0.3997 TO WS-RATE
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
               MOVE 186 TO WS-MIN
               MOVE 48202 TO WS-MAX
               MOVE 0.4008 TO WS-RATE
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
               MOVE 193 TO WS-MIN
               MOVE 48246 TO WS-MAX
               MOVE 0.4019 TO WS-RATE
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
               MOVE 200 TO WS-MIN
               MOVE 48290 TO WS-MAX
               MOVE 0.4030 TO WS-RATE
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
               MOVE 207 TO WS-MIN
               MOVE 48334 TO WS-MAX
               MOVE 0.4041 TO WS-RATE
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
               MOVE 214 TO WS-MIN
               MOVE 48378 TO WS-MAX
               MOVE 0.4052 TO WS-RATE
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
               MOVE 221 TO WS-MIN
               MOVE 48422 TO WS-MAX
               MOVE 0.4063 TO WS-RATE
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
               MOVE 228 TO WS-MIN
               MOVE 48466 TO WS-MAX
               MOVE 0.4074 TO WS-RATE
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
               MOVE 235 TO WS-MIN
               MOVE 48510 TO WS-MAX
               MOVE 0.4085 TO WS-RATE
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
               MOVE 242 TO WS-MIN
               MOVE 48554 TO WS-MAX
               MOVE 0.4096 TO WS-RATE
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
               MOVE 249 TO WS-MIN
               MOVE 48598 TO WS-MAX
               MOVE 0.4107 TO WS-RATE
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
               MOVE 256 TO WS-MIN
               MOVE 48642 TO WS-MAX
               MOVE 0.4118 TO WS-RATE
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
               MOVE 263 TO WS-MIN
               MOVE 48686 TO WS-MAX
               MOVE 0.4129 TO WS-RATE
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
               MOVE 270 TO WS-MIN
               MOVE 48730 TO WS-MAX
               MOVE 0.4140 TO WS-RATE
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
               MOVE 277 TO WS-MIN
               MOVE 48774 TO WS-MAX
               MOVE 0.4151 TO WS-RATE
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
               MOVE 284 TO WS-MIN
               MOVE 48818 TO WS-MAX
               MOVE 0.4162 TO WS-RATE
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
               MOVE 291 TO WS-MIN
               MOVE 48862 TO WS-MAX
               MOVE 0.4173 TO WS-RATE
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
               MOVE 298 TO WS-MIN
               MOVE 48906 TO WS-MAX
               MOVE 0.4184 TO WS-RATE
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
               MOVE 305 TO WS-MIN
               MOVE 48950 TO WS-MAX
               MOVE 0.4195 TO WS-RATE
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
               MOVE 312 TO WS-MIN
               MOVE 48994 TO WS-MAX
               MOVE 0.4206 TO WS-RATE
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
               MOVE 319 TO WS-MIN
               MOVE 49038 TO WS-MAX
               MOVE 0.4217 TO WS-RATE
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
               MOVE 326 TO WS-MIN
               MOVE 49082 TO WS-MAX
               MOVE 0.4228 TO WS-RATE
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
               MOVE 333 TO WS-MIN
               MOVE 49126 TO WS-MAX
               MOVE 0.4239 TO WS-RATE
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
             FROM SYNTH.BA_POLICY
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
