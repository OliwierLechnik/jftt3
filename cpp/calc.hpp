#ifndef CALC_HPP
#define CALC_HPP

#include <iostream>
#include <vector>
#include <cmath>

const long long P = 1234577;

inline long long mod(long long a) {
    return (a % P + P) % P;
}

inline long long power(long long base, long long exp) {
    long long res = 1;
    base = mod(base);
    while (exp > 0) {
        if (exp % 2 == 1) res = mod(res * base);
        base = mod(base * base);
        exp /= 2;
    }
    return res;
}

inline long long modInverse(long long n) {
    return power(n, P - 2);
}

#endif