// RUN: %clam -m32 -O0 --crab-only-cfg --crab-print-cfg --crab-track=sing-mem --crab-heap-analysis=ci-sea-dsa "%s" 2>&1 | OutputCheck %s
// CHECK: @V_[0-9]+ = 8\*i
// CHECK: @V_[0-9]+ = @V_[0-9]+\+4;
// CHECK: array_store\(@V_[0-9]+,@V_[0-9]+,5,sz=4\)
#include "clam/clam.h"

/* The region of the base pointer &devices (field name) is not tracked
   because it contains pointers, but the region of the field id is. The
   array index must be 8*i + 4 rather than an unconstrained variable. */
typedef struct {
  char *name;
  int id;
} S1;

S1 devices[4];
extern void avoid_opt(S1 *);

int main() {
  int i;
  avoid_opt(&devices[0]);
  for (i = 0; i < 4; i++) {
    devices[i].id = 5;
  }
  return devices[nd_int()].id;
}
