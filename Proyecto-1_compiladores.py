# ============================================================
#    Proyecto 1: Analizador Léxico para MiniJava
# ============================================================
#    Compiladores
#    semestre: 2026-2026 
#    Profesora: Ireri Tsipekua Rojas Próspero 
#    Equipo #1: Microslop enterprise
#    Integrantes:
#    - Claudio Castro Murillo
#    - Axel Jair Medina Cruz
#    - Daniel Cruz Enriquez
# ============================================================

import ply.lex as lex

# TOKENS
tokens = [
    # Agrupación
    'LBRACKET', 'RBRACKET',
    'LPAREN', 'RPAREN',
    'LBRACE', 'RBRACE',
    'SEMICOLON',

    # Operadores
    'EQUALS', 'AND', 'OR',
    'LT', 'GT', 'LE', 'GE',
    'PLUS', 'MINUS', 'TIMES', 'DIVIDE',
    'DOT', 'NOT', 'COMMA',

    # Literales
    'ID', 'INTEGER', 'FLOAT_CONST', 'STRING_CONST',
    
]


# PALABRAS RESERVADAS
reserved = {
    'class': 'CLASS',
    'public': 'PUBLIC',
    'static': 'STATIC',
    'void': 'VOID',
    'String': 'STRING',
    'return': 'RETURN',
    'extends': 'EXTENDS',
    'int': 'INT',
    'boolean': 'BOOLEAN',
    'float': 'FLOAT',
    'if': 'IF',
    'else': 'ELSE',
    'while': 'WHILE',
    'true': 'TRUE',
    'false': 'FALSE',
    'this': 'THIS',
    'new': 'NEW',
    'break': 'BREAK',
    'continue': 'CONTINUE',
    'switch': 'SWITCH',
    'case': 'CASE',
    'default': 'DEFAULT',
    'length': 'LENGTH',
    'null': 'NULL',
    #agrego system.out.println
    'System.out.println':'SYSTEM_OUT_PRINTLN'
}

tokens = tokens + list(reserved.values())


# TOKENS SIMPLES (OPERADORES Y AGRUPACIÓN)
# Definimos los tokens de Agrupacion, Operadores y Puntuacion con expresiones regulares.
# Agrupación
t_LBRACKET  = r'\['
t_RBRACKET  = r'\]'
t_LPAREN    = r'\('
t_RPAREN    = r'\)'
t_LBRACE    = r'\{'
t_RBRACE    = r'\}'
t_SEMICOLON = r';'

# Operadores (orden importa)
t_LE        = r'<='
t_GE        = r'>='
t_LT        = r'<'
t_GT        = r'>'
t_EQUALS    = r'='
t_AND       = r'&'
t_OR        = r'\|'
t_PLUS      = r'\+'
t_MINUS     = r'-'
t_TIMES     = r'\*'
t_DIVIDE    = r'/'
t_DOT       = r'\.'
t_NOT       = r'!'
t_COMMA     = r','

def t_SYSTEM_OUT_PRINTLN(t):
    r'System\.out\.println'
    return t

# agrego el parte de validacion de tokens
def t_ID(t):
    r'[a-zA-Z_][a-zA-Z0-9_]*'
    #if not t.value[0].islower():
     #   print(f"Error léxico: identificador mal construido '{t.value}' en línea {t.lineno}")
      #  return None

    t.type = reserved.get(t.value, 'ID')
    return t
    
def t_STRING_CONST(t):
    r'\"([^\\\n]|(\\.))*?\"'
    t.value = t.value[1:-1]
    return t

# TOKENS COMPLEJOS
#ejemplo: 3.14, 0.0001,etc.
def t_FLOAT_CONST(t):
    r'\d+\.\d+'
    t.value = float(t.value)
    return t

def t_INTEGER(t):
    r'\d+'
    valor = int(t.value)

    if valor < 0 or valor > 4294967295:
        print(f"Error léxico: número entero fuera de rango '{t.value}' en línea {t.lineno}")
        t.lexer.skip(len(t.value))
        return None

    t.value = valor
    return t

# COMENTARIOS
# Definimos una funcion para el token de comentarios
# donde se presenta un token de una linea y otra de varias lineas.
def t_COMMENT(t):
    r'//.*'
    pass

def t_COMMENT_MULTI(t):
    r'/\*(.|\n)*?\*/'
    t.lexer.lineno += t.value.count('\n')
    pass


# ERRORES ESPECÍFICOS (ANTES DE TOKENS VÁLIDOS)
# Identificadores mal construidos
#def t_ID_ERROR(t):
#    r'[A-Z][a-zA-Z0-9_]*|\d+[a-zA-Z_]+[a-zA-Z0-9_]*'  
#    print(f"Error léxico: identificador mal construido '{t.value}' en línea {t.lineno}")
#    t.lexer.skip(1)

#===============================================================
#def t_Fecha(t):
 #   r'(0[1-9]|[12][0-9]|3[01])/(0[1-9]|1[0-2])/\d{4}'
  #  t.value = t.value
   # return t

#def t_numImaginario(t):
 #   r'([+-]?\d+(\.\d+)?j[+-]\d+(\.\d+)?)'
  #  t.value = t.value
   # return t

#def t_CorreoElectronico(t):
 #   r'[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+(\.[a-zA-Z]{2,})+'
  #  t.value = t.value
   # return t
#===============================================================

# Reales mal construidos
#ejemplo: .5 0 5. ,etc.
def t_FLOAT_ERROR(t):
    r'\.\d+|\d+\.'
    print(f"Error léxico: número real mal construido '{t.value}' en línea {t.lineno}")
    t.lexer.skip(len(t.value))

#error identificador mal construido
#ejemplo: 
# 5var, var!name, var-name, etc.
#def t_ID_ERROR(t):
    #r'^[0-9]+[a-zA-Z_$][a-zA-Z0-9_$]*$|^[a-zA-Z_$][a-zA-Z0-9_$]*[^a-zA-Z0-9_$\s]+[a-zA-Z0-9_$]*$'
 #   r'\d+[a-zA-Z_$][a-zA-Z0-9_$]*|[a-zA-Z_$][a-zA-Z0-9_$]*[^a-zA-Z0-9_$\s]+[a-zA-Z0-9_$]*' 
  #  print(f"Error léxico: identificador mal construido '{t.value}' en línea {t.lineno}")
   # t.lexer.skip(1)

# CONTROL DE ESPACIOS Y LÍNEAS
t_ignore = " \t"

def t_newline(t):
    r'\n+'
    t.lexer.lineno += len(t.value)


# ERROR GENERAL
def t_error(t):
    print(f"Error léxico: símbolo no válido '{t.value[0]}' en línea {t.lineno}")
    t.lexer.skip(1)


# IMPRESIÓN DE TOKENS
# imprimimos todos los tokens que se leen del archivo con su tipo,valor y linea correspondiente
def ImprimirToken(tok):
    tipo = tok.type
    valor = tok.value
    linea = tok.lineno

    if tipo in reserved.values():
        print(f"{linea}: Palabra reservada {valor}")

    elif tipo == 'ID':
        print(f"{linea}: Identificador: {valor}")

    elif tipo == 'INTEGER':
        print(f"{linea}: Entero: {valor}")

    elif tipo == 'FLOAT_CONST':
        print(f"{linea}: Real: {valor}")

    elif tipo == 'STRING_CONST':
        print(f"{linea}: Cadena: {valor}")

    elif tipo == 'LBRACE':
        print(f"{linea}: Llave Abre")
    elif tipo == 'RBRACE':
        print(f"{linea}: Llave Cierra")
    elif tipo == 'LPAREN':
        print(f"{linea}: Paréntesis abre")
    elif tipo == 'RPAREN':
        print(f"{linea}: Paréntesis cierra")
    elif tipo == 'LBRACKET':
        print(f"{linea}: Corchete Abre")
    elif tipo == 'RBRACKET':
        print(f"{linea}: Corchete Cierra")
    elif tipo == 'SEMICOLON':
        print(f"{linea}: Punto y coma")

    elif tipo in ['PLUS', 'MINUS', 'TIMES', 'DIVIDE']:
        print(f"{linea}: Operador {valor}")

    elif tipo in ['LT', 'GT', 'LE', 'GE', 'EQUALS']:
        print(f"{linea}: Operador {valor}")

    elif tipo in ['AND', 'OR', 'NOT']:
        print(f"{linea}: Operador {valor}")

    elif tipo == 'DOT':
        print(f"{linea}: Punto")

    elif tipo == 'COMMA':
        print(f"{linea}: Coma")
    


# EJECUCIÓN: lee el archivo y se construye el analizador lexico, donde se imprime todos los tokens
lexer = lex.lex()# se construye el analizador lexico
f = open("./Ejemplo1.txt", "r", encoding='utf-8', errors='ignore') # se abre el archivo
datosIn = f.read() # se lee el archivo
lexer.input(datosIn) # se da la entrada al analizador

for tok in lexer: #se recorre el analizador
    ImprimirToken(tok) #se imprime los tokens del archivo
