       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG2C1130.
      *Persistencia DB2: Baja de cotitular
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
             UPDATE SYNTH.BG_OWNER SET STATE='I' WHERE
           ACCOUNT_ID=:CX-ACCOUNT AND CUSTOMER_ID=:CX-CUSTOMER AND
           STATE='A' AND NOT EXISTS ( SELECT 1 FROM SYNTH.BG_ACCOUNT A
           WHERE A.ACCOUNT_ID=:CX-ACCOUNT AND
           A.CUSTOMER_ID=:CX-CUSTOMER)
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'BG0007' TO CX-RESULT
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
               MOVE 'BG0007' TO CX-RESULT
               GOBACK
           END-IF.
           GOBACK.
