      ******************************************************************
      * Author: NICOLAS ALOY
      * Date: 24/05/2025
      * Purpose: Calculadora de interés compuesto
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CALCULADORA-INTERES-COMPUESTO.

       DATA DIVISION.
       FILE SECTION.

       WORKING-STORAGE SECTION.
       01 SI-NO             PIC X       VALUE "S".
       01 INTERES           PIC 99V9    VALUE 0.
       01 INTERES-DECIMAL   PIC 9V9999  VALUE 0.
       01 VALOR-PRINCIPAL   PIC 9(9)V99 VALUE 0.
       01 NUEVO-VALOR       PIC 9(9)V99 VALUE 0.
       01 INTERES-GENERADO  PIC 9(9)V99 VALUE 0.
       01 PERIODO           PIC 9999    VALUE 0.
       01 NO-PERIODOS       PIC 999     VALUE 0.
       01 CAMPO-ENTRADA     PIC X(20).  *> entrada como texto
       01 VALOR-MOSTRADO    PIC ZZZ,ZZZ,ZZ9.99.

       PROCEDURE DIVISION.
       MAIN-COMIENZA.
           PERFORM OBTENER-Y-MOSTRAR-RESULTADO
               UNTIL SI-NO = "N".

           DISPLAY "GRACIAS POR USAR LA CALCULADORA :D".
           STOP RUN.

       OBTENER-Y-MOSTRAR-RESULTADO.
           PERFORM OBTENER-VALOR-PRINCIPAL
           PERFORM OBTENER-INTERES
           PERFORM OBTENER-PERIODOS
           PERFORM CALCULAR-RESULTADO
           PERFORM MOSTRAR-RESULTADO
           PERFORM VA-DE-NUEVO.

       OBTENER-VALOR-PRINCIPAL.
           DISPLAY "INGRESE EL VALOR PRINCIPAL (0.01 a 999999999.99):"
           ACCEPT CAMPO-ENTRADA
           MOVE FUNCTION NUMVAL(CAMPO-ENTRADA) TO VALOR-PRINCIPAL
           IF VALOR-PRINCIPAL < 0.01 OR VALOR-PRINCIPAL > 999999999.99
               DISPLAY "ENTRADA INVALIDA. INTENTE NUEVAMENTE."
               GO TO OBTENER-VALOR-PRINCIPAL
           END-IF.

       OBTENER-INTERES.
           DISPLAY "INGRESE INTERES ANUAL (0.1% a 99.9%):"
           ACCEPT CAMPO-ENTRADA
           MOVE FUNCTION NUMVAL(CAMPO-ENTRADA) TO INTERES
           IF INTERES < 0.1 OR INTERES > 99.9
               DISPLAY "ENTRADA INVALIDA. INTENTE NUEVAMENTE."
               GO TO OBTENER-INTERES
           ELSE
               COMPUTE INTERES-DECIMAL = INTERES / 100
           END-IF.

       OBTENER-PERIODOS.
           DISPLAY "INGRESE NUMERO DE PERIODOS (1 a 999):"
           ACCEPT CAMPO-ENTRADA
           MOVE FUNCTION NUMVAL(CAMPO-ENTRADA) TO NO-PERIODOS
           IF NO-PERIODOS < 1 OR NO-PERIODOS > 999
               DISPLAY "NUMERO INVALIDO. INTENTE NUEVAMENTE."
               GO TO OBTENER-PERIODOS
           END-IF.

       CALCULAR-RESULTADO.
           PERFORM CALCULAR-UN-PERIODO
               VARYING PERIODO FROM 1 BY 1
               UNTIL PERIODO > NO-PERIODOS.

       CALCULAR-UN-PERIODO.
           COMPUTE INTERES-GENERADO ROUNDED =
           VALOR-PRINCIPAL * INTERES-DECIMAL.
           COMPUTE NUEVO-VALOR = VALOR-PRINCIPAL + INTERES-GENERADO.
           MOVE NUEVO-VALOR TO VALOR-PRINCIPAL.

       MOSTRAR-RESULTADO.
           MOVE NUEVO-VALOR TO VALOR-MOSTRADO
           DISPLAY "========================================="
           DISPLAY "RESULTADO FINAL: " VALOR-MOSTRADO
           DISPLAY "=========================================".

       VA-DE-NUEVO.
           DISPLAY "¿Desea calcular otro interés compuesto? (S/N):"
           ACCEPT SI-NO
           MOVE FUNCTION UPPER-CASE(SI-NO) TO SI-NO.
