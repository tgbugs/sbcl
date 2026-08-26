/* A shared library defining the same symbols as tiny.c, but with
   different behavior.  test-static.sh loads it with LOAD-SHARED-OBJECT
   into a runtime that has libsb-tiny.a linked in, to pin down which
   definition address lookups and calls use once a shared object
   defining the same symbols is loaded.  See test-priority.lisp.

   Build with:
     cc -O2 -fPIC -shared -o libsb-tiny-shadow.so tiny-shadow.c
 */

int tiny_add(int a, int b)
{
    return a + b + 1000;
}

int tiny_mul(int a, int b)
{
    return -(a * b);
}

extern const int tiny_answer;
const int tiny_answer = -42;
