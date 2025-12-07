#ifndef AST_HPP
#define AST_HPP

#include <iostream>
#include <string>
#include "calc.hpp"

struct Expr {
    virtual long long eval() = 0;
    virtual void printRPN() = 0;
    virtual ~Expr() {} 
};

struct IntLit : Expr {
    long long val;
    IntLit(long long v) : val(v) {}
    
    long long eval() override { return mod(val); }
    void printRPN() override { std::cout << val << " "; }
};

struct BinOp : Expr {
    Expr *left, *right;
    char op; // '+', '-', '*', '/', '^'

    BinOp(Expr *l, char o, Expr *r) : left(l), right(r), op(o) {}
    ~BinOp() { delete left; delete right; }

    long long eval() override {
        long long l = left->eval();
        long long r = right->eval();
        switch(op) {
            case '+': return mod(l + r);
            case '-': return mod(l - r);
            case '*': return mod(l * r);
            case '^': 
                if (r < 0) return power(modInverse(l), -r);
                return power(l, r);
            case '/': 
                if (r == 0) throw std::runtime_error("Div by zero");
                return mod(l * modInverse(r));
        }
        return 0;
    }

    void printRPN() override {
        left->printRPN();
        right->printRPN();
        std::cout << op << " ";
    }
};

struct Neg : Expr {
    Expr *child;
    Neg(Expr *c) : child(c) {}
    ~Neg() { delete child; }

    long long eval() override {
        return mod(P - child->eval());
    }

    void printRPN() override {
        child->printRPN();
        std::cout << "NEG ";
    }
};

#endif