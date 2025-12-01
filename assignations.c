//
// Created by Gilles Sérasset on 09/10/2019.
//

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include "tokens.h"
#include "lookahead_lexer.h"
#include "uthash.h"

#include "assignations.h"



/*********** Managing Symbol Table with UTHash Hash table ***************/

struct Symbol {
    int value;
    char var[100];     /* we'll use this field as the key */
    UT_hash_handle hh; /* makes this structure hashable */
};

struct Symbol *symbols = NULL;

void set_value(char var[], int val) {
    struct Symbol* symbol;
    HASH_FIND_STR( symbols, var, symbol );
    if (symbol == NULL) {
        // the symbol does not exist yet
        symbol = calloc(1, sizeof(struct Symbol));
        strcpy(symbol->var, var);
        HASH_ADD_STR( symbols, var, symbol );
    }
    symbol->value = val;
}

int get_value(char var[]) {
    struct Symbol* symbol;
    HASH_FIND_STR( symbols, var, symbol );
    if (symbol == NULL) {
        return 0;
    } else {
        return symbol->value;
    }
}

void print_symbols() {
    struct Symbol *s;

    for(s=symbols; s != NULL; s=s->hh.next) {
        fprintf(stdout, "%s = %d\n", s->var, s->value);
    }
}

/************** Grammaire *****************/

//A->x=A|E|epsilon
int A_expr(){
    int val;
    Token *t = currentToken();
    if(t == NULL){
        fprintf(stderr,"fin inattendu\n");
        fprintf(stdout,"!!! ERREUR !!!\n");
    }
    // Debuguer
    fprintf(stderr, "Entrée dans A_expr avec token: %d (%s)\n", t->type, t->text);
    if(t->type == SEMICOLON){
        consume(SEMICOLON);
        return 0;
    }
    if(t->type == VAR){
        Token *t_suiv = lookup(2); // Vérifie si le prochain token est '='
        //fprintf(stderr, "token suivant %d (%s)\n", t_suiv->type, t_suiv->text);
        if (t_suiv != NULL && t_suiv->type == ASSIGN) {
            //fprintf(stderr, "Traitement d'une assignation\n\n");
            char *nom = get_text(t); 
            consume(VAR);
            consume(ASSIGN);
            int suiv = A_expr(); 
            set_value(nom, suiv);
            return suiv;
        }
    }else {
        //fprintf(stderr, "On va dans E \n\n");
        return modulo_expr();
    }
    return 0; // si tout se passe bien, ne doit pas etre atteint.
}

//F->x|a|(A)
int prim_expr(){
    Token *t = currentToken();
    fprintf(stderr, "\nEntrée dans F avec token : %d (%s)\n", t->type, t->text);
    if(t == NULL){
        fprintf(stderr,"fin inattendu\n");
        fprintf(stdout,"!!! ERREUR !!!\n");
    }

    if(t->type == INT){
        int val = t->intValue;
        consume(INT);
        return val;
    }
    else if(t->type == VAR){
        char *nom = get_text(t);
        int val = get_value(nom);
        //free(nom);
        consume(VAR);
        return val;
    }
    else if(t->type == OPAR){
        consume(OPAR);
        int val = A_expr();
        if(currentToken() == NULL || currentToken()->type != FPAR){
            fprintf(stderr,"parenthese fermante manquante\n");
            fprintf(stdout,"!!! ERREUR !!!\n");
        }
        consume(FPAR);
        return val;

    }else{
        fprintf(stderr,"symbole par pris en compte (inattendu)\n");
        fprintf(stdout,"!!! ERREUR !!!\n");
        
    }
    return 0; // si tout se passe bien, ne doit pas etre atteint.
}

//P -> FP'
//P' -> ^FP' | epsilon
int pui_expr(){
    fprintf(stderr, "\nEntrée dans P \n");
    int base = prim_expr();//F
    
    //fprintf(stderr, "Après prim_expr, base = %d\n", base);
    //P'
    if(currentToken() != NULL && currentToken()->type == EXPON){
        //fprintf(stderr, "Détection de l'opérateur d'exponentiation : : %d (%s)\n", currentToken()->type, currentToken()->text);
        int ope = currentToken()->type;//^
        consume(ope);
        int suiv = A_expr();//A
        //fprintf(stderr, "calcul de l'exposant : %d\n", suiv);
        long res = lround(pow((double)base,(double)suiv));
        return (int)res;
    }
    fprintf(stderr, "Sortie de P avec base = %d\n", base);
    return base;
}



//T -> PT'
//T' -> *PT' | /PT' | epsilon
int mul_expr(){
    fprintf(stderr, "\nEntrée dans T \n");
    int val = pui_expr();//P
    //fprintf(stderr, "--> val = %d\n", val);
    //T'
    while (currentToken() != NULL && (currentToken()->type ==MULT || currentToken()->type ==DIV)){
        //fprintf(stderr, "Détection de l'opérateur de multiplication/division : %d (%s)\n", currentToken()->type, currentToken()->text);
        int ope = currentToken()->type;
        consume(ope);
        int suiv = pui_expr();
        if(ope == MULT){
            val = val*suiv;
        }else{
            if(suiv == 0){
                fprintf(stderr,"division par 0\n");
                fprintf(stdout,"!!! ERREUR !!!\n");
                val = 0;
                return val;
            }else{
                val = val/suiv;
            }
        }
    }
    fprintf(stderr, "Sortie de T avec val = %d\n", val);
    return val;
}


//E -> TE'
//E' -> +TE' | -TE' | epsilon
int plus_expr(){
    fprintf(stderr, "\nEntrée dans E \n");
    int val = mul_expr(); //pour aller dans T
    int ope;
    int mod;
    // on rentre dans E'
    while(currentToken() != NULL && (currentToken()->type == PLUS || currentToken()->type == MINUS)){
        //fprintf(stderr, "Détection de l'opérateur d'addition/soustraction, token : %d (%s)\n", currentToken()->type, currentToken()->text);
        ope = currentToken()->type;
        consume(ope); //token suivant
        int suiv = mul_expr(); //T
        if(ope == PLUS){
            val = val+suiv;
        }else{
            val = val-suiv;
        }
    }
    /*
    if(currentToken() != NULL && currentToken()->type==OCROCH){    // POUR LE MODULO
        consume(OCROCH);
        mod = A_expr();
        if(currentToken()->type!=FCROCH || currentToken() != NULL){
            fprintf(stderr, "manque crochet fermant\n");
            fprintf(stdout, "!!! ERREUR !!!\n");
            return 0;
        }
        consume(FCROCH);
        return val%mod;
    }*/
    fprintf(stderr, "Sortie de E avec val = %d\n", val);   
    return val;
}

int modulo_expr(){
    fprintf(stderr, "\nEntrée dans M \n");
    int val = plus_expr(); //pour aller dans E
    int mod;
    while(currentToken() != NULL && currentToken()->type==OCROCH){    // POUR LE MODULO
        fprintf(stderr, "Détection de l'opérateur de modulo, token : %d (%s)\n", currentToken()->type, currentToken()->text);
        consume(OCROCH);
        mod = plus_expr();
        if(currentToken() == NULL || currentToken()->type!=FCROCH){
            fprintf(stderr, "manque crochet fermant, token : %d (%s)\n", currentToken()->type, currentToken()->text);
            fprintf(stdout, "!!! ERREUR !!!\n");
            return 0;
        }
        consume(FCROCH);
        return val%mod;
    }
    fprintf(stderr, "Sortie de M avec val = %d\n", val);
    return val;
}

/********* PROGRAMME PRINCIPAL **************/
int main(int argc, char *argv[]) {
    // fprintf(stderr, "Lexing from %s.\n", argv[1]);
    initLexer(argv[1]);
    // APPEL A LA SOURCE DE LA GRAMMAIRE
    int res = A_expr();
    //fprintf(stderr, "\nRésultat de l'analyse : %d\n", res);
    // ON VERIFIE QUE LA GRAMMAIRE A BIEN TERMINE SON TRAVAIL A LA FIN DU MOT A ANALYSER
    if (currentToken() != NULL && currentToken()->type != SEMICOLON) {
        fprintf(stderr, "Unexpected input after assignation.\n");
        fprintf(stdout, "!!! ERREUR !!!\n");
        // Debugging: Affiche les tokens restants après l'analyse
        fprintf(stderr, "Token restant: %d (%s)\n", currentToken()->type, currentToken()->text);
        return 1;
    }
    // ET ON AFFICHE LA TABLE DES SYMBOLES
    print_symbols();
    return 0;
}

