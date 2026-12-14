       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. TC2C0010.                                            00000020
      *===============================================================  00000030
      *Consulta vigencia tabla corporativa                              00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       EXEC SQL INCLUDE SQLCA END-EXEC.                                 00000110
       EXEC SQL INCLUDE TCGTCORP END-EXEC.                              00000120
       EXEC SQL INCLUDE TCTCCORP END-EXEC.                              00000130
       LINKAGE SECTION.                                                 00000140
       01 DFHCOMMAREA.                                                  00000150
          COPY ARNC0200.                                                00000160
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000170
           MOVE '000000' TO OP-RESULT                                   00000180
           EXEC SQL                                                     00000190
             SELECT VALUE_TEXT INTO :OP-VALUE                           00000200
             FROM SYNTH.TC_CORP                                         00000210
             WHERE TABLE_ID = :OP-TABLE AND CODE = :OP-CODE             00000220
             AND STATE = 'A' AND START_DATE <= CURRENT DATE             00000230
             AND END_DATE >= CURRENT DATE                               00000240
           END-EXEC                                                     00000250
           EVALUATE SQLCODE                                             00000260
             WHEN ZERO CONTINUE                                         00000270
             WHEN 100                                                   00000280
               MOVE 'TC0001' TO OP-RESULT                               00000290
               GOBACK                                                   00000300
             WHEN OTHER                                                 00000310
               MOVE 'TC0002' TO OP-RESULT                               00000320
               GOBACK                                                   00000330
           END-EVALUATE                                                 00000340
           GOBACK.                                                      00000350
