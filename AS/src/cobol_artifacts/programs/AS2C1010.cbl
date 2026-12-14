       IDENTIFICATION DIVISION.
       PROGRAM-ID. AS2C1010.
      *Persistencia DB2: Validar producto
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
             SELECT OD_LIMIT, MAX_AMOUNT, FEE INTO :CX-LIMIT,
           :CX-AVAILABLE, :CX-HELD FROM SYNTH.AS_PRODUCT WHERE
           PRODUCT_ID=:CX-PRODUCT AND CURRENCY=:CX-CURRENCY AND
           STATE='A'
           END-EXEC.
           EVALUATE SQLCODE
             WHEN 0
               CONTINUE
             WHEN 100
               MOVE 'AS0001' TO CX-RESULT
               GOBACK
             WHEN -803
               MOVE 'AC0009' TO CX-RESULT
               GOBACK
             WHEN OTHER
               MOVE 'AC0007' TO CX-RESULT
               GOBACK
           END-EVALUATE.
           EXEC SQL
             SELECT MAX_AMOUNT INTO :CX-AVAILABLE FROM SYNTH.AS_PRODUCT
           WHERE PRODUCT_ID=:CX-PRODUCT AND CURRENCY=:CX-CURRENCY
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
      *Importe mayor al máximo del producto.
           IF CX-AMOUNT > CX-AVAILABLE
               MOVE 'AS0002' TO CX-RESULT
               GOBACK
           END-IF.
           GOBACK.
