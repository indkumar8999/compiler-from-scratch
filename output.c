#include <stdio.h>
int main(){
int a;

int b;

int c;

int d;

int n;

// This is comment
a = 0;
b = 1;
n = 10;
d = -1;
while (n > 0) {
c = 0;
c += a;
c += b;
a = 0;
a += b;
b = 0;
b += c;
printf("%d\n", b);
n += d;
}
return 0;
}