       IDENTIFICATION DIVISION.
       PROGRAM-ID. BG2C0150.
      *Debita importe positivo solo en cuenta activa y misma moneda,
      *con fondos disponibles incluyendo sobregiro; registra movimiento
      *y contabilidad.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY ACNC002.
       COPY ACNC011B.
       01 WS-LENGTH PIC S9(4) COMP VALUE 181.
       01 WS-SAVED PIC X(181).
       01 WS-DEPENDENCY-RESULT PIC X(6).
       01 WS-KEEP-CUSTOMER PIC X(12).
       01 WS-KEEP-PRODUCT PIC X(6).
       LINKAGE SECTION.
       01 DFHCOMMAREA.
          COPY ACNC001.
       PROCEDURE DIVISION USING DFHCOMMAREA.
           IF EIBCALEN NOT = CC-LENGTH
               EXEC CICS ABEND ABCODE('LENG') NODUMP END-EXEC
           END-IF.
           MOVE CC-OK TO CX-RESULT.
           CALL 'BG7C0150' USING DFHCOMMAREA.
           IF CX-RESULT NOT = CC-OK GOBACK END-IF.
      *Validar facultad de la operacion de origen
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('AC2C0010')
                COMMAREA(DFHCOMMAREA)
                LENGTH(WS-LENGTH)
                RESP(WS-RESP) RESP2(WS-RESP2)
           END-EXEC
           MOVE CX-RESULT TO WS-DEPENDENCY-RESULT
           MOVE WS-SAVED TO DFHCOMMAREA
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
               GOBACK
           END-IF
           IF WS-DEPENDENCY-RESULT NOT = CC-OK
               MOVE WS-DEPENDENCY-RESULT TO CX-RESULT
               GOBACK
           END-IF.
      *Recuperar titular principal y producto de la cuenta
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('BG2C0020')
                COMMAREA(DFHCOMMAREA)
                LENGTH(WS-LENGTH)
                RESP(WS-RESP) RESP2(WS-RESP2)
           END-EXEC
           MOVE CX-RESULT TO WS-DEPENDENCY-RESULT
           MOVE CX-CUSTOMER TO WS-KEEP-CUSTOMER
           MOVE CX-PRODUCT TO WS-KEEP-PRODUCT
           MOVE WS-SAVED TO DFHCOMMAREA
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
               GOBACK
           END-IF
           IF WS-DEPENDENCY-RESULT NOT = CC-OK
               MOVE WS-DEPENDENCY-RESULT TO CX-RESULT
               GOBACK
           END-IF
           MOVE WS-KEEP-CUSTOMER TO CX-CUSTOMER
           MOVE WS-KEEP-PRODUCT TO CX-PRODUCT.
      *Verificar cliente activo y KYC vigente
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('AI2C0010')
                COMMAREA(DFHCOMMAREA)
                LENGTH(WS-LENGTH)
                RESP(WS-RESP) RESP2(WS-RESP2)
           END-EXEC
           MOVE CX-RESULT TO WS-DEPENDENCY-RESULT
           MOVE WS-SAVED TO DFHCOMMAREA
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
               GOBACK
           END-IF
           IF WS-DEPENDENCY-RESULT NOT = CC-OK
               MOVE WS-DEPENDENCY-RESULT TO CX-RESULT
               GOBACK
           END-IF.
      *Aplicar restricciones y umbral AML
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('AL2C0010')
                COMMAREA(DFHCOMMAREA)
                LENGTH(WS-LENGTH)
                RESP(WS-RESP) RESP2(WS-RESP2)
           END-EXEC
           MOVE CX-RESULT TO WS-DEPENDENCY-RESULT
           MOVE WS-SAVED TO DFHCOMMAREA
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
               GOBACK
           END-IF
           IF WS-DEPENDENCY-RESULT NOT = CC-OK
               MOVE WS-DEPENDENCY-RESULT TO CX-RESULT
               GOBACK
           END-IF.
      *Validar producto, moneda y máximo por operación
           MOVE DFHCOMMAREA TO WS-SAVED
           EXEC CICS LINK
                PROGRAM('AS2C0010')
                COMMAREA(DFHCOMMAREA)
                LENGTH(WS-LENGTH)
                RESP(WS-RESP) RESP2(WS-RESP2)
           END-EXEC
           MOVE CX-RESULT TO WS-DEPENDENCY-RESULT
           MOVE WS-SAVED TO DFHCOMMAREA
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
               GOBACK
           END-IF
           IF WS-DEPENDENCY-RESULT NOT = CC-OK
               MOVE WS-DEPENDENCY-RESULT TO CX-RESULT
               GOBACK
           END-IF.
           CALL 'BG2C1150' USING DFHCOMMAREA.
           IF CX-RESULT NOT = CC-OK GOBACK END-IF.
      *Registrar dos partidas contables de signo opuesto
           MOVE DFHCOMMAREA TO WS-SAVED
           MOVE 'D' TO CX-KIND
           EXEC CICS LINK
                PROGRAM('BA2C0010')
                COMMAREA(DFHCOMMAREA)
                LENGTH(WS-LENGTH)
                RESP(WS-RESP) RESP2(WS-RESP2)
           END-EXEC
           MOVE CX-RESULT TO WS-DEPENDENCY-RESULT
           MOVE WS-SAVED TO DFHCOMMAREA
           IF WS-RESP NOT = DFHRESP(NORMAL)
               MOVE 'AC0006' TO CX-RESULT
               GOBACK
           END-IF
           IF WS-DEPENDENCY-RESULT NOT = CC-OK
               MOVE WS-DEPENDENCY-RESULT TO CX-RESULT
               GOBACK
           END-IF.
           MOVE CC-OK TO CX-RESULT.
           GOBACK.
