#include <stdio.h>
#include <stdlib.h>

#define MAX_DEG 32

int mod(int a, int p) {
    a %= p;
    if (a < 0) a += p;
    return a;
}


int mul(int a, int b, int p) {
    return mod(a * b, p);
}


int inv_int(int a, int p) {
    for (int x = 1; x < p; x++)
        if (mod(a * x, p) == 1) return x;
    return -1;
}



int deg(int *poly) {
    for (int i = MAX_DEG; i >= 0; i--)
        if (poly[i] != 0) return i;
    return 0;
}


void print_poly(int *a) {
    int d = deg(a);
    for (int i = d; i >= 0; i--) {
        printf("%d", a[i]);
        if (i > 0) printf("x^%d + ", i);
    }
    printf("\n");
}


void clear_poly(int *a) {
    for (int i = 0; i <= MAX_DEG; i++) a[i] = 0;
}


void copy_poly(int *dst, int *src) {
    for (int i = 0; i <= MAX_DEG; i++) dst[i] = src[i];
}


void add_poly(int *r, int *a, int *b, int p) {
    for (int i = 0; i <= MAX_DEG; i++)
        r[i] = mod(a[i] + b[i], p);
}


void sub_poly(int *r, int *a, int *b, int p) {
    for (int i = 0; i <= MAX_DEG; i++)
        r[i] = mod(a[i] - b[i], p);
}


void mul_poly(int *r, int *a, int *b, int p) {
    int temp[MAX_DEG+1];
    clear_poly(temp);

    for (int i = 0; i <= MAX_DEG; i++)
        for (int j = 0; j <= MAX_DEG; j++)
            if (i+j <= MAX_DEG)
                temp[i+j] = mod(temp[i+j] + mul(a[i], b[j], p), p);

    copy_poly(r, temp);
}


void div_poly(int *q, int *r, int *a, int *b, int p) {
    int R[MAX_DEG+1];
    int inv_lead, dA, dB, k;

    copy_poly(R, a);
    copy_poly(q, (int[MAX_DEG+1]){0});  // zero
    dA = deg(R);
    dB = deg(b);

    inv_lead = inv_int(b[dB], p);

    while (dA >= dB && !(dA==0 && R[0]==0)) {
        k = dA - dB;
        int coef = mul(R[dA], inv_lead, p);
        q[k] = mod(q[k] + coef, p);

        // Вычитаем coef * x^k * b(x) из R(x)
        for (int i = 0; i <= dB; i++) {
            R[i+k] = mod(R[i+k] - mul(coef, b[i], p), p);
        }

        dA = deg(R);
    }

    copy_poly(r, R);
}


void poly_extended_gcd(int *g, int *x, int *y, int *a, int *b, int p) {
    int r0[MAX_DEG+1], r1[MAX_DEG+1];
    int s0[MAX_DEG+1], s1[MAX_DEG+1];
    int t0[MAX_DEG+1], t1[MAX_DEG+1];

    int q[MAX_DEG+1], r[MAX_DEG+1], temp1[MAX_DEG+1], temp2[MAX_DEG+1];

    copy_poly(r0, a);
    copy_poly(r1, b);

    clear_poly(s0); s0[0] = 1;   // s0 = 1
    clear_poly(s1);              // s1 = 0
    clear_poly(t0);              // t0 = 0
    clear_poly(t1); t1[0] = 1;   // t1 = 1



    int step = 0;

    while (!(deg(r1)==0 && r1[0]==0)) {
        printf("\n--------------- ШАГ %d ---------------\n", step);
        printf("a = "); print_poly(r0);
        printf("b = "); print_poly(r1);
        
        div_poly(q, r, r0, r1, p);
        
        printf("q  = "); print_poly(q);
        printf("r  = "); print_poly(r);
        // r0 = r1, r1 = r
        copy_poly(r0, r1);
        copy_poly(r1, r);

        // s0,s1 ← s1 , s0 - q*s1
        mul_poly(temp1, q, s1, p);
        sub_poly(temp2, s0, temp1, p);

        printf("s0 = "); print_poly(s0);
        printf("s1 = "); print_poly(s1);

        copy_poly(s0, s1);
        copy_poly(s1, temp2);

        // t0,t1 ← t1 , t0 - q*t1
        mul_poly(temp1, q, t1, p);
        sub_poly(temp2, t0, temp1, p);

        printf("t0 = "); print_poly(t0);
        printf("t1 = "); print_poly(t1);

        copy_poly(t0, t1);
        copy_poly(t1, temp2);

        step++;
    }

    printf("\n================= РЕЗУЛЬТАТ =================\n");
    printf("g(x) = "); print_poly(r0);
    printf("t(x) = "); print_poly(s0);
    printf("s(x) = "); print_poly(t0);
    printf("=============================================\n\n");

    copy_poly(g, r0);
    copy_poly(x, s0);
    copy_poly(y, t0);
}



int isPrime(int n)
{
    if (n > 1)
    {
        for (int i = 2; i < n; i++)
            if (n % i == 0)
                return 1;
        return 0;
    }
    else
        return 1;
}


int main() {
    int p;
    char buf[10];
    int a[MAX_DEG+1]={0}, m[MAX_DEG+1]={0};
    int g[MAX_DEG+1], s[MAX_DEG+1], t[MAX_DEG+1];
    int g_inv;

    printf("Введите поле p (простое число до 2147483647): ");
    if(scanf("%d", &p)!=1) return 1;
    if(isPrime(p)==1)
    {
        printf("Ошибка: число не простое.\n");
        return 2;
    }

    int da;
    printf("Степень a(x) (в диапазоне от 0 до 32): ");
    if(scanf("%d", &da)!=1) return 1;
    if (da < 0 || da > MAX_DEG) {
        printf("Ошибка: степень a(x) должна быть от 0 до %d.\n", MAX_DEG);
        return 3;
    }
    printf("Коэффициенты от x^0 до x^%d (в диапазоне от -2147483648 до 2147483647): ", da);
    for (int i = 0; i <= da; i++)
    {
        if(scanf("%d", &a[i])!=1) return 1;
        a[i]=mod(a[i], p);
    }

    int dm;
    printf("Степень m(x) (в диапазоне от 0 до 32): ");
    if(scanf("%d", &dm)!=1) return 1;
    if (dm < 0 || dm > MAX_DEG) {
        printf("Ошибка: степень a(x) должна быть от 0 до %d.\n", MAX_DEG);
        return 3;
    }
    printf("Коэффициенты от x^0 до x^%d (в диапазоне от -2147483648 до 2147483647): ", dm);
    for (int i = 0; i <= dm; i++)
    {
        if(scanf("%d", &m[i])!=1) return 1;
        m[i]=mod(m[i], p);
    }

    poly_extended_gcd(g, s, t, m, a, p);


    if (deg(g) != 0) {
        printf("Обратного элемента не существует.\n");
        return 0;
    }

    g_inv = inv_int(g[0], p);
    if (g_inv < 0) {
        printf("Не удалось инвертировать gcd.\n");
        return 0;
    }

    // inverse = t * g0_inv  mod p
    for (int i = 0; i <= MAX_DEG; i++)
        t[i] = mul(t[i], g_inv, p);

    printf("\nОбратный многочлен a^{-1}(x):\n");
    print_poly(t);

    return 0;
}

