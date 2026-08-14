SubProceso EjecutarMenu(saldoActual Por Referencia)
    Definir op Como Caracter 
    Repetir
        Limpiar Pantalla
        Escribir "========================================"
        Escribir "=      CAJERO AUTOMÁTICO BANACIONAL    ="
        Escribir "========================================"
        Escribir "=                                      ="
        Escribir "=  1. CONSULTAR SALDO                  ="
        Escribir "=  2. DEPOSITAR DINERO                 ="
        Escribir "=  3. RETIRAR DINERO                   ="
        Escribir "=  4. SALIR DEL SISTEMA                ="
        Escribir "=                                      ="
        Escribir "========================================"
        Escribir "ELIGE UNA OPCIÓN (O PRESIONA 0 PARA SALIR):"
        Leer op
        
        Segun op Hacer
            "1":
                Limpiar Pantalla
                ConsultarSaldo(saldoActual)
                Escribir ""
                Escribir "----------------------------------------"
                Escribir "PRESIONE UNA TECLA PARA VOLVER AL MENÚ..."
                Esperar Tecla
            "2":
                Limpiar Pantalla
                saldoActual <- depositar(saldoActual)
                Escribir ""
                Escribir "----------------------------------------"
                Escribir "PRESIONE UNA TECLA PARA VOLVER AL MENÚ..."
                Esperar Tecla
            "3":
                Limpiar Pantalla
                saldoActual <- retirar(saldoActual)
                Escribir ""
                Escribir "----------------------------------------"
                Escribir "PRESIONE UNA TECLA PARA VOLVER AL MENÚ..."
                Esperar Tecla
            "4", "0":
                Limpiar Pantalla
                Escribir "========================================"
                Escribir "=      GRACIAS POR USAR EL CAJERO      ="
                Escribir "=             HASTA LUEGO              ="
                Escribir "========================================"
            De otro modo:
                Escribir "----------------------------------------"
                Escribir "OPCIÓN INVÁLIDA. POR FAVOR, INTENTA DE NUEVO."
                Escribir "----------------------------------------"
                Esperar 2 Segundos
        FinSegun
    Hasta Que op = "4" O op = "0" 
FinSubProceso

SubProceso ConsultarSaldo(saldo)
    Escribir "========================================"
    Escribir "=           CONSULTA DE SALDO          ="
    Escribir "========================================"
    Escribir ""
    Escribir "  SU SALDO DISPONIBLE ES DE: $", saldo
    Escribir ""
FinSubProceso

Funcion saldonuevo <- depositar(saldo)
    Definir saldonuevo Como Real
    Definir monto Como Real
    Definir entradaUsuario Como Caracter
    Definir esValido Como Logico
    
    Repetir
        Limpiar Pantalla
        Escribir "========================================"
        Escribir "=           DEPOSITAR DINERO           ="
        Escribir "========================================"
        Escribir ""
        Escribir "INGRESE EL MONTO QUE DESEA DEPOSITAR:"
        Leer entradaUsuario
        Escribir ""
        
        esValido <- ValidarEsNumero(entradaUsuario)
        
        Si esValido Entonces
            monto <- ConvertirANumero(entradaUsuario)
            Si monto > 0 Entonces
                saldonuevo <- saldo + monto
                Escribir "========================================"
                Escribir "  ¡DEPÓSITO EXITOSO!"
                Escribir "  MONTO DEPOSITADO: $", monto
                Escribir "========================================"
            Sino
                Escribir "========================================"
                Escribir "  ERROR: DEBES INGRESAR UN MONTO MAYOR A 0."
                Escribir "========================================"
                saldonuevo <- saldo 
                Escribir "PRESIONE UNA TECLA PARA REINTENTAR..."
                Esperar Tecla
                esValido <- Falso 
            FinSi
        Sino
            Escribir "========================================"
            Escribir "  ERROR: INGRESE UN NÚMERO VÁLIDO."
            Escribir "========================================"
            Escribir "PRESIONE UNA TECLA PARA REINTENTAR..."
            Esperar Tecla
        FinSi
    Hasta Que esValido
FinFuncion

Funcion saldonuevo <- retirar(saldo)
    Definir saldonuevo Como Real
    Definir monto Como Real
    Definir entradaUsuario Como Caracter
    Definir esValido Como Logico
    
    Repetir
        Limpiar Pantalla
        Escribir "========================================"
        Escribir "=            RETIRAR DINERO            ="
        Escribir "========================================"
        Escribir ""
        Escribir "INGRESE EL MONTO QUE DESEA RETIRAR:"
        Leer entradaUsuario
        Escribir ""
        
        esValido <- ValidarEsNumero(entradaUsuario)
        
        Si esValido Entonces
            monto <- ConvertirANumero(entradaUsuario)
            Si monto > 0 Entonces
                Si monto <= saldo Entonces
                    saldonuevo <- saldo - monto
                    Escribir "========================================"
                    Escribir "  ¡RETIRO EXITOSO!"
                    Escribir "  MONTO ENTREGADO: $", monto
                    Escribir "========================================"
                Sino
                    Escribir "========================================"
                    Escribir "  ERROR: FONDOS INSUFICIENTES."
                    Escribir "========================================"
                    saldonuevo <- saldo
                    Escribir "PRESIONE UNA TECLA PARA REINTENTAR..."
                    Esperar Tecla
                    esValido <- Falso 
                FinSi
            Sino
                Escribir "========================================"
                Escribir "  ERROR: EL MONTO DEBE SER MAYOR A 0."
                Escribir "========================================"
                saldonuevo <- saldo
                Escribir "PRESIONE UNA TECLA PARA REINTENTAR..."
                Esperar Tecla
                esValido <- Falso 
            FinSi
        Sino
            Escribir "========================================"
            Escribir "  ERROR: INGRESE UN NÚMERO VÁLIDO."
            Escribir "========================================"
            Escribir "PRESIONE UNA TECLA PARA REINTENTAR..."
            Esperar Tecla
        FinSi
    Hasta Que esValido
FinFuncion

Funcion correcto <- ValidarEsNumero(textoAValidar)
    Definir correcto Como Logico
    Definir i, largo, puntos Como Entero
    Definir caracterActual Como Cadena
    
    correcto <- Verdadero
    largo <- Longitud(textoAValidar)
    puntos <- 0
    
    Si largo = 0 Entonces
        correcto <- Falso
    FinSi
    
    Para i <- 1 Hasta largo Hacer
        caracterActual <- Subcadena(textoAValidar, i, i)
        Si caracterActual = "." O caracterActual = "," Entonces
            puntos <- puntos + 1
        Sino
            Si caracterActual < "0" O caracterActual > "9" Entonces
                correcto <- Falso
            FinSi
        FinSi
    FinPara
    
    Si puntos > 1 Entonces
        correcto <- Falso
    FinSi
FinFuncion

Algoritmo mi_algoritmo
    Definir nombre, contra Como Caracter
    Definir saldoActual Como Real
    saldoActual <- 1000
    
    Escribir "========================================"
    Escribir "=     BIENVENIDO AL CAJERO BANACIONAL  ="
    Escribir "========================================"
    Escribir ""
    Escribir "POR FAVOR PRESIONA UNA TECLA PARA CONTINUAR"
    Esperar Tecla
    Limpiar Pantalla
    
    Escribir "========================================"
    Escribir "  INGRESO AL SISTEMA"
    Escribir "========================================"
    Escribir "ESCRIBE TU NOMBRE:"
    Leer nombre
    Escribir ""
    
    Repetir
        Escribir "DIGITA TU CONTRASEÑA DE 4 DÍGITOS:"
        Leer contra
        
        Si Longitud(contra) <> 4 Entonces
            Escribir ""
            Escribir "----------------------------------------"
            Escribir "ERROR: LA CONTRASEÑA DEBE TENER 4 DÍGITOS"
            Escribir "----------------------------------------"
            Esperar 2 Segundos
            Limpiar Pantalla
            Escribir "========================================"
            Escribir "  INGRESO AL SISTEMA"
            Escribir "========================================"
            Escribir "NOMBRE: ", nombre
        FinSi
    Hasta Que Longitud(contra) = 4
    Limpiar Pantalla
    
    Escribir "========================================"
    Escribir "  BIENVENIDO/A: ", Mayusculas(nombre)
    Escribir "========================================"
    Esperar 1.5 Segundos
    Limpiar Pantalla
    
    Escribir "CARGANDO SISTEMA  ."
    Esperar 1 Segundos
    Limpiar Pantalla
    Escribir "CARGANDO SISTEMA  . ."
    Esperar 1 Segundos
    Limpiar Pantalla
    Escribir "CARGANDO SISTEMA  . . ."
    Esperar 1 Segundos
    Limpiar Pantalla
    
    Escribir "========================================"
    Escribir "=              ACCEDIENDO              ="
    Escribir "========================================"
    Esperar 1 Segundos
    Limpiar Pantalla
    
    EjecutarMenu(saldoActual)
FinAlgoritmo
