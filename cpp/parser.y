%{
#include <iostream>
#include "ast.hpp"  // Used in the .c file for implementation

int yylex();
void yyerror(const char *s);
%}

%code requires {
    #include "ast.hpp"
}

%union {
    long long ival;
    Expr* node;
}


%token <ival> INT
%token PLUS MINUS MUL DIV POW LPAR RPAR EOL

%type <node> expr

%left PLUS MINUS
%left MUL DIV
%precedence NEG
%nonassoc POW

%%

input:
    | input line
    ;

line:
    EOL
    | expr EOL { 
        std::cout << "Postfix: ";
        $1->printRPN();
        std::cout << std::endl;

        try {
            std::cout << "Result:  " << $1->eval() << std::endl;
        } catch (std::exception &e) {
            std::cout << "Result:  Error (" << e.what() << ")" << std::endl;
        }
        std::cout << "----------------" << std::endl;

        delete $1; 
    }
    | error EOL { yyerrok; }
    ;

expr:
      INT             { $$ = new IntLit($1); }
    | LPAR expr RPAR  { $$ = $2; }
    
    /* Building the Tree Nodes */
    | expr PLUS expr  { $$ = new BinOp($1, '+', $3); }
    | expr MINUS expr { $$ = new BinOp($1, '-', $3); }
    | expr MUL expr   { $$ = new BinOp($1, '*', $3); }
    | expr DIV expr   { $$ = new BinOp($1, '/', $3); }
    | expr POW expr   { $$ = new BinOp($1, '^', $3); }
    
    | MINUS expr %prec NEG { $$ = new Neg($2); }
    ;

%%

void yyerror(const char *s) {
    std::cerr << "Syntax Error: " << s << std::endl;
}

int main() {
    yyparse();
    return 0;
}