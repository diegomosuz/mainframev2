       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG2C1180.
      *Persistencia DB2: Constituir retención
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       EXEC SQL INCLUDE SQLCA END-EXEC.
       COPY ACNC002.
       COPY ACNC0112.
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ACNC001.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           MOVE CC-OK TO CX-RESULT.
           EXEC SQL
             UPDATE SYNTH.BG_ACCOUNT SET HELD=HELD+:CX-AMOUNT,
           UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND
           STATE='A' AND CURRENCY=:CX-CURRENCY AND
           BALANCE-HELD+OD_LIMIT>=:CX-AMOUNT AND DATE( :CX-DATE)
           >=CURRENT DATE
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'BG0002' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
      *No se cumplio el predicado de actualizacion atomica.
           IF SQLERRD(3) = ZERO
               MOVE 'BG0002' TO CX-RESULT
               GOBACK
           END-IF.
           EXEC SQL
             INSERT INTO SYNTH.BG_HOLD VALUES ( :CX-REF, :CX-ACCOUNT,
           :CX-AMOUNT, 'A', DATE( :CX-DATE) )
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AC0010' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
           GOBACK.
