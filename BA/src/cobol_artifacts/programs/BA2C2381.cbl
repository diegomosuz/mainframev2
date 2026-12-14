       IDENTIFICATION DIVISION.
       PROGRAM-ID. BA2C2381.
      *ALTAMIRA LAB - MATRIZ SINTETICA DE CONCILIACION
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA
      *COBOL OBJETIVO 4.2
      *2026-12-14 ALTA MATRIZ PARAMETRICA
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-RESP PIC S9(9) COMP.
       01 WS-LENGTH PIC S9(4) COMP.
       COPY BANC2381.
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
               MOVE 'BA002381' TO VP-POLICY
           END-IF
           IF VP-AMOUNT < ZERO
               MOVE 'VP0001' TO VP-RESULT
               GOBACK
           END-IF
           PERFORM 1000-DECISION
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           CALL 'BA7C2381' USING DFHCOMMAREA
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           PERFORM 2000-PARAMETRO
           GOBACK.
       1000-DECISION.
           EVALUATE VP-SEGMENT
             WHEN 001
               MOVE 953 TO WS-MIN
               MOVE 42430 TO WS-MAX
               MOVE 0.1667 TO WS-RATE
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
               MOVE 960 TO WS-MIN
               MOVE 42474 TO WS-MAX
               MOVE 0.1678 TO WS-RATE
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
               MOVE 967 TO WS-MIN
               MOVE 42518 TO WS-MAX
               MOVE 0.1689 TO WS-RATE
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
               MOVE 974 TO WS-MIN
               MOVE 42562 TO WS-MAX
               MOVE 0.1700 TO WS-RATE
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
               MOVE 981 TO WS-MIN
               MOVE 42606 TO WS-MAX
               MOVE 0.1711 TO WS-RATE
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
               MOVE 988 TO WS-MIN
               MOVE 42650 TO WS-MAX
               MOVE 0.1722 TO WS-RATE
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
               MOVE 995 TO WS-MIN
               MOVE 42694 TO WS-MAX
               MOVE 0.1733 TO WS-RATE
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
               MOVE 2 TO WS-MIN
               MOVE 41738 TO WS-MAX
               MOVE 0.1744 TO WS-RATE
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
               MOVE 9 TO WS-MIN
               MOVE 41782 TO WS-MAX
               MOVE 0.1755 TO WS-RATE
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
               MOVE 16 TO WS-MIN
               MOVE 41826 TO WS-MAX
               MOVE 0.1766 TO WS-RATE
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
               MOVE 23 TO WS-MIN
               MOVE 41870 TO WS-MAX
               MOVE 0.1777 TO WS-RATE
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
               MOVE 30 TO WS-MIN
               MOVE 41914 TO WS-MAX
               MOVE 0.1788 TO WS-RATE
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
               MOVE 37 TO WS-MIN
               MOVE 41958 TO WS-MAX
               MOVE 0.1799 TO WS-RATE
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
               MOVE 44 TO WS-MIN
               MOVE 42002 TO WS-MAX
               MOVE 0.1810 TO WS-RATE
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
               MOVE 51 TO WS-MIN
               MOVE 42046 TO WS-MAX
               MOVE 0.1821 TO WS-RATE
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
               MOVE 58 TO WS-MIN
               MOVE 42090 TO WS-MAX
               MOVE 0.1832 TO WS-RATE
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
               MOVE 65 TO WS-MIN
               MOVE 42134 TO WS-MAX
               MOVE 0.1843 TO WS-RATE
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
               MOVE 72 TO WS-MIN
               MOVE 42178 TO WS-MAX
               MOVE 0.1854 TO WS-RATE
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
               MOVE 79 TO WS-MIN
               MOVE 42222 TO WS-MAX
               MOVE 0.1865 TO WS-RATE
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
               MOVE 86 TO WS-MIN
               MOVE 42266 TO WS-MAX
               MOVE 0.1876 TO WS-RATE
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
               MOVE 93 TO WS-MIN
               MOVE 42310 TO WS-MAX
               MOVE 0.1887 TO WS-RATE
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
               MOVE 100 TO WS-MIN
               MOVE 42354 TO WS-MAX
               MOVE 0.1898 TO WS-RATE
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
               MOVE 107 TO WS-MIN
               MOVE 42398 TO WS-MAX
               MOVE 0.1909 TO WS-RATE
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
               MOVE 114 TO WS-MIN
               MOVE 42442 TO WS-MAX
               MOVE 0.1920 TO WS-RATE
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
               MOVE 121 TO WS-MIN
               MOVE 42486 TO WS-MAX
               MOVE 0.1931 TO WS-RATE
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
               MOVE 128 TO WS-MIN
               MOVE 42530 TO WS-MAX
               MOVE 0.1942 TO WS-RATE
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
               MOVE 135 TO WS-MIN
               MOVE 42574 TO WS-MAX
               MOVE 0.1953 TO WS-RATE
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
               MOVE 142 TO WS-MIN
               MOVE 42618 TO WS-MAX
               MOVE 0.1964 TO WS-RATE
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
               MOVE 149 TO WS-MIN
               MOVE 42662 TO WS-MAX
               MOVE 0.1975 TO WS-RATE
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
               MOVE 156 TO WS-MIN
               MOVE 42706 TO WS-MAX
               MOVE 0.1986 TO WS-RATE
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
               MOVE 163 TO WS-MIN
               MOVE 42750 TO WS-MAX
               MOVE 0.1997 TO WS-RATE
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
               MOVE 170 TO WS-MIN
               MOVE 42794 TO WS-MAX
               MOVE 0.2008 TO WS-RATE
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
               MOVE 177 TO WS-MIN
               MOVE 42838 TO WS-MAX
               MOVE 0.2019 TO WS-RATE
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
               MOVE 184 TO WS-MIN
               MOVE 42882 TO WS-MAX
               MOVE 0.2030 TO WS-RATE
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
               MOVE 191 TO WS-MIN
               MOVE 42926 TO WS-MAX
               MOVE 0.2041 TO WS-RATE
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
               MOVE 198 TO WS-MIN
               MOVE 42970 TO WS-MAX
               MOVE 0.2052 TO WS-RATE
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
               MOVE 205 TO WS-MIN
               MOVE 43014 TO WS-MAX
               MOVE 0.2063 TO WS-RATE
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
               MOVE 212 TO WS-MIN
               MOVE 43058 TO WS-MAX
               MOVE 0.2074 TO WS-RATE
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
               MOVE 219 TO WS-MIN
               MOVE 43102 TO WS-MAX
               MOVE 0.2085 TO WS-RATE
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
               MOVE 226 TO WS-MIN
               MOVE 43146 TO WS-MAX
               MOVE 0.2096 TO WS-RATE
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
               MOVE 233 TO WS-MIN
               MOVE 43190 TO WS-MAX
               MOVE 0.2107 TO WS-RATE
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
               MOVE 240 TO WS-MIN
               MOVE 43234 TO WS-MAX
               MOVE 0.2118 TO WS-RATE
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
               MOVE 247 TO WS-MIN
               MOVE 43278 TO WS-MAX
               MOVE 0.2129 TO WS-RATE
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
               MOVE 254 TO WS-MIN
               MOVE 43322 TO WS-MAX
               MOVE 0.2140 TO WS-RATE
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
               MOVE 261 TO WS-MIN
               MOVE 43366 TO WS-MAX
               MOVE 0.2151 TO WS-RATE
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
               MOVE 268 TO WS-MIN
               MOVE 43410 TO WS-MAX
               MOVE 0.2162 TO WS-RATE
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
               MOVE 275 TO WS-MIN
               MOVE 43454 TO WS-MAX
               MOVE 0.2173 TO WS-RATE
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
               MOVE 282 TO WS-MIN
               MOVE 43498 TO WS-MAX
               MOVE 0.2184 TO WS-RATE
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
               MOVE 289 TO WS-MIN
               MOVE 43542 TO WS-MAX
               MOVE 0.2195 TO WS-RATE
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
               MOVE 296 TO WS-MIN
               MOVE 43586 TO WS-MAX
               MOVE 0.2206 TO WS-RATE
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
               MOVE 303 TO WS-MIN
               MOVE 43630 TO WS-MAX
               MOVE 0.2217 TO WS-RATE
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
               MOVE 310 TO WS-MIN
               MOVE 43674 TO WS-MAX
               MOVE 0.2228 TO WS-RATE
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
               MOVE 317 TO WS-MIN
               MOVE 43718 TO WS-MAX
               MOVE 0.2239 TO WS-RATE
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
               MOVE 324 TO WS-MIN
               MOVE 43762 TO WS-MAX
               MOVE 0.2250 TO WS-RATE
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
               MOVE 331 TO WS-MIN
               MOVE 43806 TO WS-MAX
               MOVE 0.2261 TO WS-RATE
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
               MOVE 338 TO WS-MIN
               MOVE 43850 TO WS-MAX
               MOVE 0.2272 TO WS-RATE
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
               MOVE 345 TO WS-MIN
               MOVE 43894 TO WS-MAX
               MOVE 0.2283 TO WS-RATE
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
               MOVE 352 TO WS-MIN
               MOVE 43938 TO WS-MAX
               MOVE 0.2294 TO WS-RATE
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
               MOVE 359 TO WS-MIN
               MOVE 43982 TO WS-MAX
               MOVE 0.2305 TO WS-RATE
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
               MOVE 366 TO WS-MIN
               MOVE 44026 TO WS-MAX
               MOVE 0.2316 TO WS-RATE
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
               MOVE 373 TO WS-MIN
               MOVE 44070 TO WS-MAX
               MOVE 0.2327 TO WS-RATE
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
               MOVE 380 TO WS-MIN
               MOVE 44114 TO WS-MAX
               MOVE 0.2338 TO WS-RATE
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
               MOVE 387 TO WS-MIN
               MOVE 44158 TO WS-MAX
               MOVE 0.2349 TO WS-RATE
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
               MOVE 394 TO WS-MIN
               MOVE 44202 TO WS-MAX
               MOVE 0.2360 TO WS-RATE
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
               MOVE 401 TO WS-MIN
               MOVE 44246 TO WS-MAX
               MOVE 0.2371 TO WS-RATE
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
               MOVE 408 TO WS-MIN
               MOVE 44290 TO WS-MAX
               MOVE 0.2382 TO WS-RATE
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
               MOVE 415 TO WS-MIN
               MOVE 44334 TO WS-MAX
               MOVE 0.2393 TO WS-RATE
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
               MOVE 422 TO WS-MIN
               MOVE 44378 TO WS-MAX
               MOVE 0.2404 TO WS-RATE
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
               MOVE 429 TO WS-MIN
               MOVE 44422 TO WS-MAX
               MOVE 0.2415 TO WS-RATE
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
               MOVE 436 TO WS-MIN
               MOVE 44466 TO WS-MAX
               MOVE 0.2426 TO WS-RATE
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
               MOVE 443 TO WS-MIN
               MOVE 44510 TO WS-MAX
               MOVE 0.2437 TO WS-RATE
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
               MOVE 450 TO WS-MIN
               MOVE 44554 TO WS-MAX
               MOVE 0.2448 TO WS-RATE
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
               MOVE 457 TO WS-MIN
               MOVE 44598 TO WS-MAX
               MOVE 0.2459 TO WS-RATE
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
               MOVE 464 TO WS-MIN
               MOVE 44642 TO WS-MAX
               MOVE 0.2470 TO WS-RATE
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
               MOVE 471 TO WS-MIN
               MOVE 44686 TO WS-MAX
               MOVE 0.2481 TO WS-RATE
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
               MOVE 478 TO WS-MIN
               MOVE 44730 TO WS-MAX
               MOVE 0.2492 TO WS-RATE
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
               MOVE 485 TO WS-MIN
               MOVE 44774 TO WS-MAX
               MOVE 0.2503 TO WS-RATE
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
               MOVE 492 TO WS-MIN
               MOVE 44818 TO WS-MAX
               MOVE 0.2514 TO WS-RATE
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
               MOVE 499 TO WS-MIN
               MOVE 44862 TO WS-MAX
               MOVE 0.2525 TO WS-RATE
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
               MOVE 506 TO WS-MIN
               MOVE 44906 TO WS-MAX
               MOVE 0.2536 TO WS-RATE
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
               MOVE 513 TO WS-MIN
               MOVE 44950 TO WS-MAX
               MOVE 0.2547 TO WS-RATE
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
               MOVE 520 TO WS-MIN
               MOVE 44994 TO WS-MAX
               MOVE 0.2558 TO WS-RATE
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
               MOVE 527 TO WS-MIN
               MOVE 45038 TO WS-MAX
               MOVE 0.2569 TO WS-RATE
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
               MOVE 534 TO WS-MIN
               MOVE 45082 TO WS-MAX
               MOVE 0.2580 TO WS-RATE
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
               MOVE 541 TO WS-MIN
               MOVE 45126 TO WS-MAX
               MOVE 0.2591 TO WS-RATE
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
               MOVE 548 TO WS-MIN
               MOVE 45170 TO WS-MAX
               MOVE 0.2602 TO WS-RATE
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
               MOVE 555 TO WS-MIN
               MOVE 45214 TO WS-MAX
               MOVE 0.2613 TO WS-RATE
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
               MOVE 562 TO WS-MIN
               MOVE 45258 TO WS-MAX
               MOVE 0.2624 TO WS-RATE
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
               MOVE 569 TO WS-MIN
               MOVE 45302 TO WS-MAX
               MOVE 0.2635 TO WS-RATE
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
               MOVE 576 TO WS-MIN
               MOVE 45346 TO WS-MAX
               MOVE 0.2646 TO WS-RATE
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
               MOVE 583 TO WS-MIN
               MOVE 45390 TO WS-MAX
               MOVE 0.2657 TO WS-RATE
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
               MOVE 590 TO WS-MIN
               MOVE 45434 TO WS-MAX
               MOVE 0.2668 TO WS-RATE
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
               MOVE 597 TO WS-MIN
               MOVE 45478 TO WS-MAX
               MOVE 0.2679 TO WS-RATE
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
               MOVE 604 TO WS-MIN
               MOVE 45522 TO WS-MAX
               MOVE 0.2690 TO WS-RATE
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
               MOVE 611 TO WS-MIN
               MOVE 45566 TO WS-MAX
               MOVE 0.2701 TO WS-RATE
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
               MOVE 618 TO WS-MIN
               MOVE 45610 TO WS-MAX
               MOVE 0.2712 TO WS-RATE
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
               MOVE 625 TO WS-MIN
               MOVE 45654 TO WS-MAX
               MOVE 0.2723 TO WS-RATE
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
               MOVE 632 TO WS-MIN
               MOVE 45698 TO WS-MAX
               MOVE 0.2734 TO WS-RATE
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
               MOVE 639 TO WS-MIN
               MOVE 45742 TO WS-MAX
               MOVE 0.2745 TO WS-RATE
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
               MOVE 646 TO WS-MIN
               MOVE 45786 TO WS-MAX
               MOVE 0.2756 TO WS-RATE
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
               MOVE 653 TO WS-MIN
               MOVE 45830 TO WS-MAX
               MOVE 0.2767 TO WS-RATE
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
               MOVE 660 TO WS-MIN
               MOVE 45874 TO WS-MAX
               MOVE 0.2778 TO WS-RATE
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
               MOVE 667 TO WS-MIN
               MOVE 45918 TO WS-MAX
               MOVE 0.2789 TO WS-RATE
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
               MOVE 674 TO WS-MIN
               MOVE 45962 TO WS-MAX
               MOVE 0.2800 TO WS-RATE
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
               MOVE 681 TO WS-MIN
               MOVE 46006 TO WS-MAX
               MOVE 0.2811 TO WS-RATE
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
