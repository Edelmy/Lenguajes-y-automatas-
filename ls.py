#Edelmy Chay Examen 
# Importamos herramientas para crear nuestro analizador de palabras y frases
import ply.lex as lex     # Esto se encarga de dividir el texto en pedacitos llamados "tokens"
import ply.yacc as yacc   # Esto se encarga de entender cómo se organizan esos tokens (como si fuera gramática)

# === LÉXICO ===
# Vamos a decirle qué palabras o símbolos queremos reconocer

# Esta es la lista de tipos de palabras (tokens) que vamos a entender
tokens = (
    'ID',       # Nombres como 'a', 'promedio', etc.
    'NUMBER',   # Números como 2 o 3.14
    'PLUS',     # El símbolo +
    'DIVIDE',   # El símbolo /
    'EQUALS',   # El símbolo =
    'LPAREN',   # El símbolo (
    'RPAREN',   # El símbolo )
    'SEMI',     # El símbolo ;
    'TYPE',     # Las palabras 'int' o 'float'
    'RESTA', 
    'MULTI'
)

# Estas son las reglas para reconocer símbolos
t_PLUS    = r'\+'
t_DIVIDE  = r'/'
t_EQUALS  = r'='
t_LPAREN  = r'\('
t_RPAREN  = r'\)'
t_SEMI    = r';'
t_RESTA = r'-'
t_MULTI = r'\*'
# Esta función reconoce los tipos de datos: int o float
def t_TYPE(t):
    r'int|float'
    return t

# Esta función reconoce nombres (como 'a', 'promedio', etc.)
def t_ID(t):
    r'[a-zA-Z_][a-zA-Z0-9_]*'
    return t

# Esta función reconoce números (como 42 o 3.14)
def t_NUMBER(t):
    r'\d+(\.\d+)?'
    # Si el número tiene un punto, lo convierte en decimal (float)
    t.value = float(t.value) if '.' in t.value else int(t.value)
    return t

# Ignorar espacios, tabulaciones y saltos de línea
t_ignore = ' \t\n'

# Si encuentra algo raro, imprime un mensaje
def t_error(t):
    print(f"Carácter ilegal: '{t.value[0]}'")
    t.lexer.skip(1)

# Creamos el analizador de palabras
lexer = lex.lex()

# === SINTAXIS ===
# Aquí decimos cómo deben organizarse las palabras

# Estas reglas dicen qué operación tiene prioridad
precedence = (
    ('left', 'PLUS', 'RESTA'),    # El + se evalúa de izquierda a derecha
    ('left', 'DIVIDE', 'MULTI'),  # El / también se evalúa de izquierda a derecha
)

# Esta regla dice cómo se ve una asignación completa
def p_statement_assign(p):
    'statement : TYPE ID EQUALS expression SEMI'
    # Por ejemplo: float promedio = (a + b) / 2;
    p[0] = ('assign', p[1], p[2], p[4])

# Esta regla permite sumar o dividir expresiones
def p_expression_binop(p):
    '''expression : expression PLUS expression
                  | expression DIVIDE expression
                  | expression RESTA expression
                  | expression MULTI expression'''
    p[0] = (p[2], p[1], p[3])  # Crea un árbol como ('+', algo, algo)

# Esta regla permite usar paréntesis
def p_expression_group(p):
    'expression : LPAREN expression RPAREN'
    p[0] = p[2]

# Esta regla permite usar números directamente
def p_expression_number(p):
    'expression : NUMBER'
    p[0] = ('num', p[1])

# Esta regla permite usar variables como 'a', 'b'
def p_expression_id(p):
    'expression : ID'
    p[0] = ('id', p[1])

# Si hay un error en la gramática, muestra un mensaje
def p_error(p):
    msj = f"cerca de '{p.value}'" if p else "al final de la entrada"
    print(f"Error de sintaxis: {msj}")
# Creamos el analizador de frases (parser)
parser = yacc.yacc()

# === FUNCION PARA IMPRIMIR EL ARBOL BONITO ===
def print_pretty_tree(node, prefix="", es_ultimo=True):
    conector = "╚══ " if es_ultimo else "╠══ "
    if isinstance(node, tuple):
        print(prefix + conector + str(node[0]))
        hijos = node[1:]
        # El prefijo para los hijos agrega espacio o línea vertical
        nuevo_prefix = prefix + ("    " if es_ultimo else "║   ")
        for i, child in enumerate(hijos):
            ultimo = (i == len(hijos) - 1)
            print_pretty_tree(child, nuevo_prefix, ultimo)
    else:
        print(prefix + conector + str(node))

# === PRUEBA ===
# Este es el texto que vamos a analizar
code = "float complejo = 28 * (25/5) + 22 - 6; "

print("=== TOKENS DETECTADOS ===")
lexer.input(code)
for tok in lexer:
    print(tok)
print("")

# Analizamos el texto
result = parser.parse(code)

print(code)
print("")
# Mostramos el resultado de forma bonita
print("=== ÁRBOL DE SINTAXIS (AST) ===")
print_pretty_tree(result, "", True)
print("")