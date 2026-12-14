       IDENTIFICATION DIVISION.
       PROGRAM-ID. AC2C2334.
      *ALTAMIRA LAB - MATRIZ SINTETICA DE AUDITORIA
      *VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA
      *COBOL OBJETIVO 4.2
      *2026-12-14 ALTA MATRIZ PARAMETRICA
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-RESP PIC S9(9) COMP.
       01 WS-LENGTH PIC S9(4) COMP.
       COPY ACNC2334.
       01 WS-PGM PIC X(8).
       EXEC SQL INCLUDE SQLCA END-EXEC.
       EXEC SQL INCLUDE ACGTPOL END-EXEC.
       EXEC SQL INCLUDE ACTCPOL END-EXEC.
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ARNC0100.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           MOVE '000000' TO VP-RESULT
           MOVE ZERO TO VP-RATE
           IF VP-POLICY = SPACES
               MOVE 'AC002334' TO VP-POLICY
           END-IF
           IF VP-AMOUNT < ZERO
               MOVE 'VP0001' TO VP-RESULT
               GOBACK
           END-IF
           PERFORM 1000-DECISION
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           CALL 'AC7C2334' USING DFHCOMMAREA
           IF VP-RESULT NOT = '000000' GOBACK END-IF
           MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH
           EXEC CICS LINK
             PROGRAM('TC2C0900')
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
               MOVE 342 TO WS-MIN
               MOVE 41020 TO WS-MAX
               MOVE 0.1338 TO WS-RATE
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
               MOVE 349 TO WS-MIN
               MOVE 41064 TO WS-MAX
               MOVE 0.1349 TO WS-RATE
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
               MOVE 356 TO WS-MIN
               MOVE 41108 TO WS-MAX
               MOVE 0.1360 TO WS-RATE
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
               MOVE 363 TO WS-MIN
               MOVE 41152 TO WS-MAX
               MOVE 0.1371 TO WS-RATE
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
               MOVE 370 TO WS-MIN
               MOVE 41196 TO WS-MAX
               MOVE 0.1382 TO WS-RATE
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
               MOVE 377 TO WS-MIN
               MOVE 41240 TO WS-MAX
               MOVE 0.1393 TO WS-RATE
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
               MOVE 384 TO WS-MIN
               MOVE 41284 TO WS-MAX
               MOVE 0.1404 TO WS-RATE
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
               MOVE 391 TO WS-MIN
               MOVE 41328 TO WS-MAX
               MOVE 0.1415 TO WS-RATE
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
               MOVE 398 TO WS-MIN
               MOVE 41372 TO WS-MAX
               MOVE 0.1426 TO WS-RATE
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
               MOVE 405 TO WS-MIN
               MOVE 41416 TO WS-MAX
               MOVE 0.1437 TO WS-RATE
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
               MOVE 412 TO WS-MIN
               MOVE 41460 TO WS-MAX
               MOVE 0.1448 TO WS-RATE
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
               MOVE 419 TO WS-MIN
               MOVE 41504 TO WS-MAX
               MOVE 0.1459 TO WS-RATE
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
               MOVE 426 TO WS-MIN
               MOVE 41548 TO WS-MAX
               MOVE 0.1470 TO WS-RATE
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
               MOVE 433 TO WS-MIN
               MOVE 41592 TO WS-MAX
               MOVE 0.1481 TO WS-RATE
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
               MOVE 440 TO WS-MIN
               MOVE 41636 TO WS-MAX
               MOVE 0.1492 TO WS-RATE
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
               MOVE 447 TO WS-MIN
               MOVE 41680 TO WS-MAX
               MOVE 0.1503 TO WS-RATE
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
               MOVE 454 TO WS-MIN
               MOVE 41724 TO WS-MAX
               MOVE 0.1514 TO WS-RATE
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
               MOVE 461 TO WS-MIN
               MOVE 41768 TO WS-MAX
               MOVE 0.1525 TO WS-RATE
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
               MOVE 468 TO WS-MIN
               MOVE 41812 TO WS-MAX
               MOVE 0.1536 TO WS-RATE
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
               MOVE 475 TO WS-MIN
               MOVE 41856 TO WS-MAX
               MOVE 0.1547 TO WS-RATE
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
               MOVE 482 TO WS-MIN
               MOVE 41900 TO WS-MAX
               MOVE 0.1558 TO WS-RATE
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
               MOVE 489 TO WS-MIN
               MOVE 41944 TO WS-MAX
               MOVE 0.1569 TO WS-RATE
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
               MOVE 496 TO WS-MIN
               MOVE 41988 TO WS-MAX
               MOVE 0.1580 TO WS-RATE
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
               MOVE 503 TO WS-MIN
               MOVE 42032 TO WS-MAX
               MOVE 0.1591 TO WS-RATE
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
               MOVE 510 TO WS-MIN
               MOVE 42076 TO WS-MAX
               MOVE 0.1602 TO WS-RATE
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
               MOVE 517 TO WS-MIN
               MOVE 42120 TO WS-MAX
               MOVE 0.1613 TO WS-RATE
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
               MOVE 524 TO WS-MIN
               MOVE 42164 TO WS-MAX
               MOVE 0.1624 TO WS-RATE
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
               MOVE 531 TO WS-MIN
               MOVE 42208 TO WS-MAX
               MOVE 0.1635 TO WS-RATE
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
               MOVE 538 TO WS-MIN
               MOVE 42252 TO WS-MAX
               MOVE 0.1646 TO WS-RATE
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
               MOVE 545 TO WS-MIN
               MOVE 42296 TO WS-MAX
               MOVE 0.1657 TO WS-RATE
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
               MOVE 552 TO WS-MIN
               MOVE 42340 TO WS-MAX
               MOVE 0.1668 TO WS-RATE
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
               MOVE 559 TO WS-MIN
               MOVE 42384 TO WS-MAX
               MOVE 0.1679 TO WS-RATE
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
               MOVE 566 TO WS-MIN
               MOVE 42428 TO WS-MAX
               MOVE 0.1690 TO WS-RATE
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
               MOVE 573 TO WS-MIN
               MOVE 42472 TO WS-MAX
               MOVE 0.1701 TO WS-RATE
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
               MOVE 580 TO WS-MIN
               MOVE 42516 TO WS-MAX
               MOVE 0.1712 TO WS-RATE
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
               MOVE 587 TO WS-MIN
               MOVE 42560 TO WS-MAX
               MOVE 0.1723 TO WS-RATE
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
               MOVE 594 TO WS-MIN
               MOVE 42604 TO WS-MAX
               MOVE 0.1734 TO WS-RATE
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
               MOVE 601 TO WS-MIN
               MOVE 42648 TO WS-MAX
               MOVE 0.1745 TO WS-RATE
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
               MOVE 608 TO WS-MIN
               MOVE 42692 TO WS-MAX
               MOVE 0.1756 TO WS-RATE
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
               MOVE 615 TO WS-MIN
               MOVE 42736 TO WS-MAX
               MOVE 0.1767 TO WS-RATE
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
               MOVE 622 TO WS-MIN
               MOVE 42780 TO WS-MAX
               MOVE 0.1778 TO WS-RATE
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
               MOVE 629 TO WS-MIN
               MOVE 42824 TO WS-MAX
               MOVE 0.1789 TO WS-RATE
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
               MOVE 636 TO WS-MIN
               MOVE 42868 TO WS-MAX
               MOVE 0.1800 TO WS-RATE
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
               MOVE 643 TO WS-MIN
               MOVE 42912 TO WS-MAX
               MOVE 0.1811 TO WS-RATE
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
               MOVE 650 TO WS-MIN
               MOVE 42956 TO WS-MAX
               MOVE 0.1822 TO WS-RATE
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
               MOVE 657 TO WS-MIN
               MOVE 43000 TO WS-MAX
               MOVE 0.1833 TO WS-RATE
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
               MOVE 664 TO WS-MIN
               MOVE 43044 TO WS-MAX
               MOVE 0.1844 TO WS-RATE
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
               MOVE 671 TO WS-MIN
               MOVE 43088 TO WS-MAX
               MOVE 0.1855 TO WS-RATE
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
               MOVE 678 TO WS-MIN
               MOVE 43132 TO WS-MAX
               MOVE 0.1866 TO WS-RATE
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
               MOVE 685 TO WS-MIN
               MOVE 43176 TO WS-MAX
               MOVE 0.1877 TO WS-RATE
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
               MOVE 692 TO WS-MIN
               MOVE 43220 TO WS-MAX
               MOVE 0.1888 TO WS-RATE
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
               MOVE 699 TO WS-MIN
               MOVE 43264 TO WS-MAX
               MOVE 0.1899 TO WS-RATE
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
               MOVE 706 TO WS-MIN
               MOVE 43308 TO WS-MAX
               MOVE 0.1910 TO WS-RATE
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
               MOVE 713 TO WS-MIN
               MOVE 43352 TO WS-MAX
               MOVE 0.1921 TO WS-RATE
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
               MOVE 720 TO WS-MIN
               MOVE 43396 TO WS-MAX
               MOVE 0.1932 TO WS-RATE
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
               MOVE 727 TO WS-MIN
               MOVE 43440 TO WS-MAX
               MOVE 0.1943 TO WS-RATE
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
               MOVE 734 TO WS-MIN
               MOVE 43484 TO WS-MAX
               MOVE 0.1954 TO WS-RATE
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
               MOVE 741 TO WS-MIN
               MOVE 43528 TO WS-MAX
               MOVE 0.1965 TO WS-RATE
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
               MOVE 748 TO WS-MIN
               MOVE 43572 TO WS-MAX
               MOVE 0.1976 TO WS-RATE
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
               MOVE 755 TO WS-MIN
               MOVE 43616 TO WS-MAX
               MOVE 0.1987 TO WS-RATE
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
               MOVE 762 TO WS-MIN
               MOVE 43660 TO WS-MAX
               MOVE 0.1998 TO WS-RATE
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
               MOVE 769 TO WS-MIN
               MOVE 43704 TO WS-MAX
               MOVE 0.2009 TO WS-RATE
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
               MOVE 776 TO WS-MIN
               MOVE 43748 TO WS-MAX
               MOVE 0.2020 TO WS-RATE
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
               MOVE 783 TO WS-MIN
               MOVE 43792 TO WS-MAX
               MOVE 0.2031 TO WS-RATE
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
               MOVE 790 TO WS-MIN
               MOVE 43836 TO WS-MAX
               MOVE 0.2042 TO WS-RATE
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
               MOVE 797 TO WS-MIN
               MOVE 43880 TO WS-MAX
               MOVE 0.2053 TO WS-RATE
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
               MOVE 804 TO WS-MIN
               MOVE 43924 TO WS-MAX
               MOVE 0.2064 TO WS-RATE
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
               MOVE 811 TO WS-MIN
               MOVE 43968 TO WS-MAX
               MOVE 0.2075 TO WS-RATE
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
               MOVE 818 TO WS-MIN
               MOVE 44012 TO WS-MAX
               MOVE 0.2086 TO WS-RATE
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
               MOVE 825 TO WS-MIN
               MOVE 44056 TO WS-MAX
               MOVE 0.2097 TO WS-RATE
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
               MOVE 832 TO WS-MIN
               MOVE 44100 TO WS-MAX
               MOVE 0.2108 TO WS-RATE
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
               MOVE 839 TO WS-MIN
               MOVE 44144 TO WS-MAX
               MOVE 0.2119 TO WS-RATE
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
               MOVE 846 TO WS-MIN
               MOVE 44188 TO WS-MAX
               MOVE 0.2130 TO WS-RATE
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
               MOVE 853 TO WS-MIN
               MOVE 44232 TO WS-MAX
               MOVE 0.2141 TO WS-RATE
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
               MOVE 860 TO WS-MIN
               MOVE 44276 TO WS-MAX
               MOVE 0.2152 TO WS-RATE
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
               MOVE 867 TO WS-MIN
               MOVE 44320 TO WS-MAX
               MOVE 0.2163 TO WS-RATE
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
               MOVE 874 TO WS-MIN
               MOVE 44364 TO WS-MAX
               MOVE 0.2174 TO WS-RATE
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
               MOVE 881 TO WS-MIN
               MOVE 44408 TO WS-MAX
               MOVE 0.2185 TO WS-RATE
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
               MOVE 888 TO WS-MIN
               MOVE 44452 TO WS-MAX
               MOVE 0.2196 TO WS-RATE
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
               MOVE 895 TO WS-MIN
               MOVE 44496 TO WS-MAX
               MOVE 0.2207 TO WS-RATE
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
               MOVE 902 TO WS-MIN
               MOVE 44540 TO WS-MAX
               MOVE 0.2218 TO WS-RATE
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
               MOVE 909 TO WS-MIN
               MOVE 44584 TO WS-MAX
               MOVE 0.2229 TO WS-RATE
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
               MOVE 916 TO WS-MIN
               MOVE 44628 TO WS-MAX
               MOVE 0.2240 TO WS-RATE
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
               MOVE 923 TO WS-MIN
               MOVE 44672 TO WS-MAX
               MOVE 0.2251 TO WS-RATE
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
               MOVE 930 TO WS-MIN
               MOVE 44716 TO WS-MAX
               MOVE 0.2262 TO WS-RATE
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
               MOVE 937 TO WS-MIN
               MOVE 44760 TO WS-MAX
               MOVE 0.2273 TO WS-RATE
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
               MOVE 944 TO WS-MIN
               MOVE 44804 TO WS-MAX
               MOVE 0.2284 TO WS-RATE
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
               MOVE 951 TO WS-MIN
               MOVE 44848 TO WS-MAX
               MOVE 0.2295 TO WS-RATE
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
               MOVE 958 TO WS-MIN
               MOVE 44892 TO WS-MAX
               MOVE 0.2306 TO WS-RATE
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
               MOVE 965 TO WS-MIN
               MOVE 44936 TO WS-MAX
               MOVE 0.2317 TO WS-RATE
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
               MOVE 972 TO WS-MIN
               MOVE 44980 TO WS-MAX
               MOVE 0.2328 TO WS-RATE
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
               MOVE 979 TO WS-MIN
               MOVE 45024 TO WS-MAX
               MOVE 0.2339 TO WS-RATE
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
               MOVE 986 TO WS-MIN
               MOVE 45068 TO WS-MAX
               MOVE 0.2350 TO WS-RATE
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
               MOVE 993 TO WS-MIN
               MOVE 45112 TO WS-MAX
               MOVE 0.2361 TO WS-RATE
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
               MOVE 0 TO WS-MIN
               MOVE 44156 TO WS-MAX
               MOVE 0.2372 TO WS-RATE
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
               MOVE 7 TO WS-MIN
               MOVE 44200 TO WS-MAX
               MOVE 0.2383 TO WS-RATE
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
               MOVE 14 TO WS-MIN
               MOVE 44244 TO WS-MAX
               MOVE 0.2394 TO WS-RATE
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
               MOVE 21 TO WS-MIN
               MOVE 44288 TO WS-MAX
               MOVE 0.2405 TO WS-RATE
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
               MOVE 28 TO WS-MIN
               MOVE 44332 TO WS-MAX
               MOVE 0.2416 TO WS-RATE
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
               MOVE 35 TO WS-MIN
               MOVE 44376 TO WS-MAX
               MOVE 0.2427 TO WS-RATE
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
               MOVE 42 TO WS-MIN
               MOVE 44420 TO WS-MAX
               MOVE 0.2438 TO WS-RATE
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
               MOVE 49 TO WS-MIN
               MOVE 44464 TO WS-MAX
               MOVE 0.2449 TO WS-RATE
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
               MOVE 56 TO WS-MIN
               MOVE 44508 TO WS-MAX
               MOVE 0.2460 TO WS-RATE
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
               MOVE 63 TO WS-MIN
               MOVE 44552 TO WS-MAX
               MOVE 0.2471 TO WS-RATE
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
               MOVE 70 TO WS-MIN
               MOVE 44596 TO WS-MAX
               MOVE 0.2482 TO WS-RATE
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
             FROM SYNTH.AC_POLICY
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
