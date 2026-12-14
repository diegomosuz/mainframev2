       IDENTIFICATION DIVISION.
       PROGRAM-ID. AS2C1030.
      *Persistencia DB2: Modificar parámetros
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
             UPDATE SYNTH.AS_PRODUCT SET MAX_AMOUNT=:CX-AMOUNT,
           OD_LIMIT=:CX-LIMIT, FEE=:CX-HELD WHERE PRODUCT_ID=:CX-PRODUCT
           AND CURRENCY=:CX-CURRENCY AND STATE='A'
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
