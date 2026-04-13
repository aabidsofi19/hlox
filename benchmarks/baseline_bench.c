#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#define N 100000000

double now() {
  struct timespec t;
  clock_gettime(CLOCK_MONOTONIC, &t);
  return t.tv_sec + t.tv_nsec * 1e-9;
}

int main() {
  double start, end;

  start = now();
  int32_t *arr = malloc(sizeof(int32_t) * N);
  for (int i = 0; i < N; i++)
    arr[i] = i;
  end = now();
  printf("allocate+fill: %.3f sec\n", end - start);

  start = now();
  long long sum = 0;
  for (int i = 0; i < N; i++)
    sum += arr[i];
  end = now();
  printf("sum: %.3f sec\n", end - start);

  printf("sum=%lld\n", sum);
  free(arr);
}
