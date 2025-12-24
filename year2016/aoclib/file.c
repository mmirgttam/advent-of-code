#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

char *slurp(const char *file) {
  FILE *fp = fopen(file, "rb");
  assert(fp);
  fseek(fp, 0, SEEK_END);
  long len = ftell(fp);
  fseek(fp, 0, SEEK_SET);

  char *buf = malloc(len + 1);
  assert(buf);
  size_t read = fread(buf, 1, len, fp);
  buf[read] = '\0';

  fclose(fp);
  return buf;
}
