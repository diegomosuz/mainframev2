       IDENTIFICATION DIVISION.                                         00000010
       PROGRAM-ID. BG1C0430.                                            00000020
      *===============================================================  00000030
      *Conversion identificador legacy a cuenta Altamira                00000040
      *PROGRAMA SINTETICO - NO ES FUENTE DEL BANCO                      00000050
      *2026-12-14  ALTA LAB V2 / TARJETA DE MODIFICACION                00000060
      *===============================================================  00000070
       ENVIRONMENT DIVISION.                                            00000080
       DATA DIVISION.                                                   00000090
       WORKING-STORAGE SECTION.                                         00000100
       01 WS-LEN PIC S9(4) COMP.                                        00000110
       01 WS-RESP PIC S9(9) COMP.                                       00000120
       01 WS-PGM PIC X(8).                                              00000130
       01 WS-CONV.                                                      00000140
          COPY BGNCCONV.                                                00000150
       LINKAGE SECTION.                                                 00000160
       01 DFHCOMMAREA.                                                  00000170
          COPY ARNC0200.                                                00000180
       PROCEDURE DIVISION USING DFHCOMMAREA.                            00000190
           MOVE '000000' TO OP-RESULT                                   00000200
           EXEC CICS READ FILE('BGCVMAP')                               00000210
              RIDFLD(OP-ACCOUNT) INTO(WS-CONV)                          00000220
              RESP(WS-RESP) END-EXEC                                    00000230
           IF WS-RESP = DFHRESP(NOTFND)                                 00000240
               MOVE 'BG0043' TO OP-RESULT                               00000250
           ELSE IF WS-RESP NOT = DFHRESP(NORMAL)                        00000260
               MOVE 'AC0006' TO OP-RESULT                               00000270
           ELSE IF CV-STATE NOT = 'A'                                   00000280
               MOVE 'BG0044' TO OP-RESULT                               00000290
           ELSE                                                         00000300
               MOVE CV-ACCOUNT TO OP-ACCOUNT                            00000310
           END-IF END-IF END-IF.                                        00000320
           GOBACK.                                                      00000330
