// RUN: %clam -m32 -O0 --crab-only-cfg --crab-print-cfg --crab-track=sing-mem --crab-heap-analysis=ci-sea-dsa "%s" 2>&1 | OutputCheck %s
// CHECK: @V_[0-9]+ = 4\*call[0-9]*\+@V_[0-9]+;
// CHECK: array_store\(@V_[0-9]+,@V_[0-9]+,5,sz=4\)
// CHECK: @V_[0-9]+ = 4\*call[0-9]*\+@V_[0-9]+;
// CHECK: array_store\(@V_[0-9]+,@V_[0-9]+,6,sz=4\)
#include "clam/clam.h"

/* row[j] and row[k] are GEPs of another GEP (row). The array index must be
   12*i + 4*j rather than an unconstrained variable. */
int a[4][3];

int main() {
  int i = nd_int();
  int j = nd_int();
  int k = nd_int();
  int *row = a[i];
  row[j] = 5;
  row[k] = 6;
  return a[nd_int()][nd_int()];
}
