       IDENTIFICATION DIVISION.
       PROGRAM-ID. BA2C1010.
      *Persistencia DB2: Contabilizar movimiento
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
             INSERT INTO SYNTH.BA_ENTRY VALUES ( :CX-REF, :CX-ACCOUNT,
           :CX-KIND, '1', 'DEPOSITS', :CX-CURRENCY, CASE WHEN
           :CX-KIND='D' THEN :CX-AMOUNT ELSE -:CX-AMOUNT END, CURRENT
           DATE)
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
           EXEC SQL
             INSERT INTO SYNTH.BA_ENTRY VALUES ( :CX-REF, :CX-ACCOUNT,
           :CX-KIND, '2', 'CLEARING', :CX-CURRENCY, CASE WHEN
           :CX-KIND='D' THEN -:CX-AMOUNT ELSE :CX-AMOUNT END, CURRENT
           DATE)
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
