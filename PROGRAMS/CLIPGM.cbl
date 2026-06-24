IDENTIFICATION DIVISION.
       PROGRAM-ID. CLIPGM.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY CLIENTES.
       COPY CLIMAP1.

       LINKAGE SECTION.
       01 DFHCOMMAREA.
          05 COM-CODCLI       PIC 9(06).

       PROCEDURE DIVISION USING DFHCOMMAREA.
           EXEC CICS
               RECEIVE MAP('CLIMAP1')
                       MAPSET('CLIMAPA')
                       INTO(CLIMAP1I)
           END-EXEC.

           EVALUATE EIBAID
               WHEN DFHPF3
                   EXEC CICS RETURN END-EXEC
               WHEN DFHPF5
                   PERFORM BUSCAR-CLIENTE
               WHEN DFHPF6
                   PERFORM SALVAR-CLIENTE
           END-EVALUATE.

           EXEC CICS
               SEND MAP('CLIMAP1')
                    MAPSET('CLIMAPA')
                    FROM(CLIMAP1O)
           END-EXEC.

           EXEC CICS
               RETURN
           END-EXEC.

       BUSCAR-CLIENTE.
           MOVE CODCLII TO COM-CODCLI.
           EXEC CICS READ
               FILE('CLIENTES')
               INTO(REG-CLIENTE)
               RIDFLD(COM-CODCLI)
           END-EXEC.
           IF EIBRESP = DFHRESP(NORMAL)
               MOVE NOME TO NOMEI
               MOVE TELEFONE TO TELEFONEI
               MOVE CIDADE TO CIDADEI
               MOVE 'CLIENTE ENCONTRADO' TO MSGO
           ELSE
               MOVE 'CLIENTE NAO ENCONTRADO' TO MSGO
           END-IF.

       SALVAR-CLIENTE.
           EXEC CICS READ UPDATE
               FILE('CLIENTES')
               INTO(REG-CLIENTE)
               RIDFLD(COM-CODCLI)
           END-EXEC.
           MOVE TELEFONEO TO TELEFONE.
           MOVE CIDADEO TO CIDADE.
           EXEC CICS REWRITE
               FILE('CLIENTES')
               FROM(REG-CLIENTE)
           END-EXEC.
           MOVE 'ALTERACAO REALIZADA' TO MSGO.