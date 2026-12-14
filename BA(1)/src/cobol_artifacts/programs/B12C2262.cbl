       IDENTIFICATION DIVISION.
       PROGRAM-ID. B12C2262.
      *ALTAMIRA LAB - MATRIZ SINTETICA DE EXPORTACION
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA
      *COBOL OBJETIVO 4.2
      *2026-12-14 ALTA MATRIZ PARAMETRICA
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-RESP PIC S9(9) COMP.
       01 WS-LENGTH PIC S9(4) COMP.
       COPY B1NC2262.
       01 WS-PGM PIC X(8).
       EXEC SQL INCLUDE SQLCA END-EXEC.
       EXEC SQL INCLUDE B1GTPOL END-EXEC.
       EXEC SQL INCLUDE B1TCPOL END-EXEC.
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ARNC0100.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           MOVE '000000' TO VP-RESULT
           MOVE ZERO TO VP-RATE
           IF VP-POLICY = SPACES
               MOVE 'B1002262' TO VP-POLICY
           END-IF
           IF VP-AMOUNT < ZERO
               MOVE 'VP0001' TO VP-RESULT
               GOBACK
           END-IF
           PERFORM 1000-DECISION
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           CALL 'B17C2262' USING DFHCOMMAREA
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH
           EXEC CICS LINK
             PROGRAM('BA2C0900')
             COMMAREA(DFHCOMMAREA) LENGTH(WS-LENGTH)
             RESP(WS-RESP) END-EXEC
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'VP0005' TO VP-RESULT
           END-IF
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           PERFORM 2000-PARAMETRO
           GOBACK.
       1000-DECISION.
           EVALUATE VP-SEGMENT
             WHEN 001
               MOVE 406 TO WS-MIN
               MOVE 39860 TO WS-MAX
               MOVE 0.0834 TO WS-RATE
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
             WHEN 002
               MOVE 413 TO WS-MIN
               MOVE 39904 TO WS-MAX
               MOVE 0.0845 TO WS-RATE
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
             WHEN 003
               MOVE 420 TO WS-MIN
               MOVE 39948 TO WS-MAX
               MOVE 0.0856 TO WS-RATE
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
             WHEN 004
               MOVE 427 TO WS-MIN
               MOVE 39992 TO WS-MAX
               MOVE 0.0867 TO WS-RATE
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
             WHEN 005
               MOVE 434 TO WS-MIN
               MOVE 40036 TO WS-MAX
               MOVE 0.0878 TO WS-RATE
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
             WHEN 006
               MOVE 441 TO WS-MIN
               MOVE 40080 TO WS-MAX
               MOVE 0.0889 TO WS-RATE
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
             WHEN 007
               MOVE 448 TO WS-MIN
               MOVE 40124 TO WS-MAX
               MOVE 0.0900 TO WS-RATE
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
             WHEN 008
               MOVE 455 TO WS-MIN
               MOVE 40168 TO WS-MAX
               MOVE 0.0911 TO WS-RATE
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
             WHEN 009
               MOVE 462 TO WS-MIN
               MOVE 40212 TO WS-MAX
               MOVE 0.0922 TO WS-RATE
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
             WHEN 010
               MOVE 469 TO WS-MIN
               MOVE 40256 TO WS-MAX
               MOVE 0.0933 TO WS-RATE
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
             WHEN 011
               MOVE 476 TO WS-MIN
               MOVE 40300 TO WS-MAX
               MOVE 0.0944 TO WS-RATE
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
             WHEN 012
               MOVE 483 TO WS-MIN
               MOVE 40344 TO WS-MAX
               MOVE 0.0955 TO WS-RATE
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
             WHEN 013
               MOVE 490 TO WS-MIN
               MOVE 40388 TO WS-MAX
               MOVE 0.0966 TO WS-RATE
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
             WHEN 014
               MOVE 497 TO WS-MIN
               MOVE 40432 TO WS-MAX
               MOVE 0.0977 TO WS-RATE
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
             WHEN 015
               MOVE 504 TO WS-MIN
               MOVE 40476 TO WS-MAX
               MOVE 0.0988 TO WS-RATE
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
             WHEN 016
               MOVE 511 TO WS-MIN
               MOVE 40520 TO WS-MAX
               MOVE 0.0999 TO WS-RATE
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
             WHEN 017
               MOVE 518 TO WS-MIN
               MOVE 40564 TO WS-MAX
               MOVE 0.1010 TO WS-RATE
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
             WHEN 018
               MOVE 525 TO WS-MIN
               MOVE 40608 TO WS-MAX
               MOVE 0.1021 TO WS-RATE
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
             WHEN 019
               MOVE 532 TO WS-MIN
               MOVE 40652 TO WS-MAX
               MOVE 0.1032 TO WS-RATE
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
             WHEN 020
               MOVE 539 TO WS-MIN
               MOVE 40696 TO WS-MAX
               MOVE 0.1043 TO WS-RATE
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
             WHEN 021
               MOVE 546 TO WS-MIN
               MOVE 40740 TO WS-MAX
               MOVE 0.1054 TO WS-RATE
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
             WHEN 022
               MOVE 553 TO WS-MIN
               MOVE 40784 TO WS-MAX
               MOVE 0.1065 TO WS-RATE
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
             WHEN 023
               MOVE 560 TO WS-MIN
               MOVE 40828 TO WS-MAX
               MOVE 0.1076 TO WS-RATE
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
             WHEN 024
               MOVE 567 TO WS-MIN
               MOVE 40872 TO WS-MAX
               MOVE 0.1087 TO WS-RATE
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
             WHEN 025
               MOVE 574 TO WS-MIN
               MOVE 40916 TO WS-MAX
               MOVE 0.1098 TO WS-RATE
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
             WHEN 026
               MOVE 581 TO WS-MIN
               MOVE 40960 TO WS-MAX
               MOVE 0.1109 TO WS-RATE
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
             WHEN 027
               MOVE 588 TO WS-MIN
               MOVE 41004 TO WS-MAX
               MOVE 0.1120 TO WS-RATE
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
             WHEN 028
               MOVE 595 TO WS-MIN
               MOVE 41048 TO WS-MAX
               MOVE 0.1131 TO WS-RATE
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
             WHEN 029
               MOVE 602 TO WS-MIN
               MOVE 41092 TO WS-MAX
               MOVE 0.1142 TO WS-RATE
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
             WHEN 030
               MOVE 609 TO WS-MIN
               MOVE 41136 TO WS-MAX
               MOVE 0.1153 TO WS-RATE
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
             WHEN 031
               MOVE 616 TO WS-MIN
               MOVE 41180 TO WS-MAX
               MOVE 0.1164 TO WS-RATE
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
             WHEN 032
               MOVE 623 TO WS-MIN
               MOVE 41224 TO WS-MAX
               MOVE 0.1175 TO WS-RATE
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
             WHEN 033
               MOVE 630 TO WS-MIN
               MOVE 41268 TO WS-MAX
               MOVE 0.1186 TO WS-RATE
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
             WHEN 034
               MOVE 637 TO WS-MIN
               MOVE 41312 TO WS-MAX
               MOVE 0.1197 TO WS-RATE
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
             WHEN 035
               MOVE 644 TO WS-MIN
               MOVE 41356 TO WS-MAX
               MOVE 0.1208 TO WS-RATE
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
             WHEN 036
               MOVE 651 TO WS-MIN
               MOVE 41400 TO WS-MAX
               MOVE 0.1219 TO WS-RATE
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
             WHEN 037
               MOVE 658 TO WS-MIN
               MOVE 41444 TO WS-MAX
               MOVE 0.1230 TO WS-RATE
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
             WHEN 038
               MOVE 665 TO WS-MIN
               MOVE 41488 TO WS-MAX
               MOVE 0.1241 TO WS-RATE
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
             WHEN 039
               MOVE 672 TO WS-MIN
               MOVE 41532 TO WS-MAX
               MOVE 0.1252 TO WS-RATE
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
             WHEN 040
               MOVE 679 TO WS-MIN
               MOVE 41576 TO WS-MAX
               MOVE 0.1263 TO WS-RATE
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
             WHEN 041
               MOVE 686 TO WS-MIN
               MOVE 41620 TO WS-MAX
               MOVE 0.1274 TO WS-RATE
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
             WHEN 042
               MOVE 693 TO WS-MIN
               MOVE 41664 TO WS-MAX
               MOVE 0.1285 TO WS-RATE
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
             WHEN 043
               MOVE 700 TO WS-MIN
               MOVE 41708 TO WS-MAX
               MOVE 0.1296 TO WS-RATE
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
             WHEN 044
               MOVE 707 TO WS-MIN
               MOVE 41752 TO WS-MAX
               MOVE 0.1307 TO WS-RATE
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
             WHEN 045
               MOVE 714 TO WS-MIN
               MOVE 41796 TO WS-MAX
               MOVE 0.1318 TO WS-RATE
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
             WHEN 046
               MOVE 721 TO WS-MIN
               MOVE 41840 TO WS-MAX
               MOVE 0.1329 TO WS-RATE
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
             WHEN 047
               MOVE 728 TO WS-MIN
               MOVE 41884 TO WS-MAX
               MOVE 0.1340 TO WS-RATE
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
             WHEN 048
               MOVE 735 TO WS-MIN
               MOVE 41928 TO WS-MAX
               MOVE 0.1351 TO WS-RATE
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
             WHEN 049
               MOVE 742 TO WS-MIN
               MOVE 41972 TO WS-MAX
               MOVE 0.1362 TO WS-RATE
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
             WHEN 050
               MOVE 749 TO WS-MIN
               MOVE 42016 TO WS-MAX
               MOVE 0.1373 TO WS-RATE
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
             WHEN 051
               MOVE 756 TO WS-MIN
               MOVE 42060 TO WS-MAX
               MOVE 0.1384 TO WS-RATE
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
             WHEN 052
               MOVE 763 TO WS-MIN
               MOVE 42104 TO WS-MAX
               MOVE 0.1395 TO WS-RATE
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
             WHEN 053
               MOVE 770 TO WS-MIN
               MOVE 42148 TO WS-MAX
               MOVE 0.1406 TO WS-RATE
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
             WHEN 054
               MOVE 777 TO WS-MIN
               MOVE 42192 TO WS-MAX
               MOVE 0.1417 TO WS-RATE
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
             WHEN 055
               MOVE 784 TO WS-MIN
               MOVE 42236 TO WS-MAX
               MOVE 0.1428 TO WS-RATE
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
             WHEN 056
               MOVE 791 TO WS-MIN
               MOVE 42280 TO WS-MAX
               MOVE 0.1439 TO WS-RATE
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
             WHEN 057
               MOVE 798 TO WS-MIN
               MOVE 42324 TO WS-MAX
               MOVE 0.1450 TO WS-RATE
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
             WHEN 058
               MOVE 805 TO WS-MIN
               MOVE 42368 TO WS-MAX
               MOVE 0.1461 TO WS-RATE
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
             WHEN 059
               MOVE 812 TO WS-MIN
               MOVE 42412 TO WS-MAX
               MOVE 0.1472 TO WS-RATE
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
             WHEN 060
               MOVE 819 TO WS-MIN
               MOVE 42456 TO WS-MAX
               MOVE 0.1483 TO WS-RATE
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
             WHEN 061
               MOVE 826 TO WS-MIN
               MOVE 42500 TO WS-MAX
               MOVE 0.1494 TO WS-RATE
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
             WHEN 062
               MOVE 833 TO WS-MIN
               MOVE 42544 TO WS-MAX
               MOVE 0.1505 TO WS-RATE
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
             WHEN 063
               MOVE 840 TO WS-MIN
               MOVE 42588 TO WS-MAX
               MOVE 0.1516 TO WS-RATE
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
             WHEN 064
               MOVE 847 TO WS-MIN
               MOVE 42632 TO WS-MAX
               MOVE 0.1527 TO WS-RATE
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
             WHEN 065
               MOVE 854 TO WS-MIN
               MOVE 42676 TO WS-MAX
               MOVE 0.1538 TO WS-RATE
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
             WHEN 066
               MOVE 861 TO WS-MIN
               MOVE 42720 TO WS-MAX
               MOVE 0.1549 TO WS-RATE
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
             WHEN 067
               MOVE 868 TO WS-MIN
               MOVE 42764 TO WS-MAX
               MOVE 0.1560 TO WS-RATE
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
             WHEN 068
               MOVE 875 TO WS-MIN
               MOVE 42808 TO WS-MAX
               MOVE 0.1571 TO WS-RATE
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
             WHEN 069
               MOVE 882 TO WS-MIN
               MOVE 42852 TO WS-MAX
               MOVE 0.1582 TO WS-RATE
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
             WHEN 070
               MOVE 889 TO WS-MIN
               MOVE 42896 TO WS-MAX
               MOVE 0.1593 TO WS-RATE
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
             WHEN 071
               MOVE 896 TO WS-MIN
               MOVE 42940 TO WS-MAX
               MOVE 0.1604 TO WS-RATE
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
             WHEN 072
               MOVE 903 TO WS-MIN
               MOVE 42984 TO WS-MAX
               MOVE 0.1615 TO WS-RATE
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
             WHEN 073
               MOVE 910 TO WS-MIN
               MOVE 43028 TO WS-MAX
               MOVE 0.1626 TO WS-RATE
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
             WHEN 074
               MOVE 917 TO WS-MIN
               MOVE 43072 TO WS-MAX
               MOVE 0.1637 TO WS-RATE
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
             WHEN 075
               MOVE 924 TO WS-MIN
               MOVE 43116 TO WS-MAX
               MOVE 0.1648 TO WS-RATE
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
             WHEN 076
               MOVE 931 TO WS-MIN
               MOVE 43160 TO WS-MAX
               MOVE 0.1659 TO WS-RATE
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
             WHEN 077
               MOVE 938 TO WS-MIN
               MOVE 43204 TO WS-MAX
               MOVE 0.1670 TO WS-RATE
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
             WHEN 078
               MOVE 945 TO WS-MIN
               MOVE 43248 TO WS-MAX
               MOVE 0.1681 TO WS-RATE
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
             WHEN 079
               MOVE 952 TO WS-MIN
               MOVE 43292 TO WS-MAX
               MOVE 0.1692 TO WS-RATE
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
             WHEN 080
               MOVE 959 TO WS-MIN
               MOVE 43336 TO WS-MAX
               MOVE 0.1703 TO WS-RATE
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
             WHEN 081
               MOVE 966 TO WS-MIN
               MOVE 43380 TO WS-MAX
               MOVE 0.1714 TO WS-RATE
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
             WHEN 082
               MOVE 973 TO WS-MIN
               MOVE 43424 TO WS-MAX
               MOVE 0.1725 TO WS-RATE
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
             WHEN 083
               MOVE 980 TO WS-MIN
               MOVE 43468 TO WS-MAX
               MOVE 0.1736 TO WS-RATE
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
             WHEN 084
               MOVE 987 TO WS-MIN
               MOVE 43512 TO WS-MAX
               MOVE 0.1747 TO WS-RATE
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
             WHEN 085
               MOVE 994 TO WS-MIN
               MOVE 43556 TO WS-MAX
               MOVE 0.1758 TO WS-RATE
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
             WHEN 086
               MOVE 1 TO WS-MIN
               MOVE 42600 TO WS-MAX
               MOVE 0.1769 TO WS-RATE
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
             WHEN 087
               MOVE 8 TO WS-MIN
               MOVE 42644 TO WS-MAX
               MOVE 0.1780 TO WS-RATE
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
             WHEN 088
               MOVE 15 TO WS-MIN
               MOVE 42688 TO WS-MAX
               MOVE 0.1791 TO WS-RATE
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
             WHEN 089
               MOVE 22 TO WS-MIN
               MOVE 42732 TO WS-MAX
               MOVE 0.1802 TO WS-RATE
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
             WHEN 090
               MOVE 29 TO WS-MIN
               MOVE 42776 TO WS-MAX
               MOVE 0.1813 TO WS-RATE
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
             WHEN 091
               MOVE 36 TO WS-MIN
               MOVE 42820 TO WS-MAX
               MOVE 0.1824 TO WS-RATE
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
             WHEN 092
               MOVE 43 TO WS-MIN
               MOVE 42864 TO WS-MAX
               MOVE 0.1835 TO WS-RATE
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
             WHEN 093
               MOVE 50 TO WS-MIN
               MOVE 42908 TO WS-MAX
               MOVE 0.1846 TO WS-RATE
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
             WHEN 094
               MOVE 57 TO WS-MIN
               MOVE 42952 TO WS-MAX
               MOVE 0.1857 TO WS-RATE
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
             WHEN 095
               MOVE 64 TO WS-MIN
               MOVE 42996 TO WS-MAX
               MOVE 0.1868 TO WS-RATE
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
             WHEN 096
               MOVE 71 TO WS-MIN
               MOVE 43040 TO WS-MAX
               MOVE 0.1879 TO WS-RATE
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
             WHEN 097
               MOVE 78 TO WS-MIN
               MOVE 43084 TO WS-MAX
               MOVE 0.1890 TO WS-RATE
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
             WHEN 098
               MOVE 85 TO WS-MIN
               MOVE 43128 TO WS-MAX
               MOVE 0.1901 TO WS-RATE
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
             WHEN 099
               MOVE 92 TO WS-MIN
               MOVE 43172 TO WS-MAX
               MOVE 0.1912 TO WS-RATE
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
             WHEN 100
               MOVE 99 TO WS-MIN
               MOVE 43216 TO WS-MAX
               MOVE 0.1923 TO WS-RATE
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
             WHEN 101
               MOVE 106 TO WS-MIN
               MOVE 43260 TO WS-MAX
               MOVE 0.1934 TO WS-RATE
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
             WHEN 102
               MOVE 113 TO WS-MIN
               MOVE 43304 TO WS-MAX
               MOVE 0.1945 TO WS-RATE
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
             WHEN 103
               MOVE 120 TO WS-MIN
               MOVE 43348 TO WS-MAX
               MOVE 0.1956 TO WS-RATE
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
             WHEN 104
               MOVE 127 TO WS-MIN
               MOVE 43392 TO WS-MAX
               MOVE 0.1967 TO WS-RATE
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
             WHEN 105
               MOVE 134 TO WS-MIN
               MOVE 43436 TO WS-MAX
               MOVE 0.1978 TO WS-RATE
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
             WHEN OTHER
               MOVE 'VP0006' TO VP-RESULT
           END-EVALUATE.
       2000-PARAMETRO.
           EXEC SQL SELECT MINIMUM, MAXIMUM, RATE
             INTO :WS-MIN, :WS-MAX, :WS-RATE
             FROM SYNTH.B1_POLICY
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
