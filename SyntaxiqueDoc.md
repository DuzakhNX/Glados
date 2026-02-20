Voici les différentes choses concernant la syntaxe de notre Glados. C'est un langage qui s'inspire du langage de programmation C, le langage "Cados", sauf que c'est un langage non typé.


- Types
- Logical operators
- Arithmetic operators
- Conditional statements
- Loops
- Functions
- Comments


## Expression and Statement

<syntax> ::= "" | <statement> <syntax>

<const> ::= <string> | <char> | <list> | <int> | <float> | <bool> | <nil>

<line> ::= <ternary> | <const> | <symbol> | "(" <line> ")"

<statement> ::= <line> ";" | <if-syntax> | <while-statement> | <for-statement>


<if-syntax> ::= <if-statement> <else-if-statement> <else-statement>

<if-statement> ::= "if" "(" <condition> ")" "{" <code-block> "}"
<else-if-statement> ::= "" | "else-if" "(" <condition> ")" "{" <code-block> "}" <else-if-statement>
<else-statement> ::= "" | "else" "{" <code-block> "}"


<while-statement> ::= "while" "(" <condition> ")" "{" <code-block> "}"


<for-statement> ::= "for" "(" <line> ";" <line> ";" <line> ")" "{" <code-block> "}"


<condition> ::= <line>


<code-block> ::= <syntax>


<ternary> ::= <line> "?" <line> ":" <line>


## Les types

<char> ::= 'a'-'z' | 'A'-'Z'
<string> ::= '"' 'a'-'z' | 'A'-'Z' '"'
<int> ::= "" | '0'-'9' <int>
<float> ::= <int> "." <int>
<bool> ::= "True" | "False"
<nil> ::= "nil"


## Logical operators and arithmetic Operator

`+`
`-`
`*`
`/`
`%`
`>`
`<`
`<=`
`>=`
`=`
`==`
`and`
`or`
`not`


Exemple de code Cados:


def NameFunction (params, params2..., paramsn)
{
    value = 2;

    if (value == params1) {
        ...
    } else {
        ...
    }
    return False;
}
