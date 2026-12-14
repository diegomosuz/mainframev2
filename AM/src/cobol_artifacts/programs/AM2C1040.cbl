       IDENTIFICATION DIVISION.
       PROGRAM-ID. AM2C1040.
      *Persistencia DB2: Cancelar tarjeta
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
             UPDATE SYNTH.AM_CARD SET STATE='C' WHERE CARD_ID=:CX-REF
           AND STATE IN ( 'A', 'B')  AND NOT EXISTS ( SELECT 1 FROM
           SYNTH.AM_PURCHASE WHERE CARD_ID=:CX-REF AND STATE='P')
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
      *No se cumplio el predicado de actualizacion atomica.
           IF SQLERRD(3) = ZERO
               MOVE 'AC0010' TO CX-RESULT
               GOBACK
           END-IF.
           GOBACK.
