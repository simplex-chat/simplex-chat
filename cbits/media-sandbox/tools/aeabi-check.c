#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#define __aeabi_l2f tested_l2f
#define __aeabi_ul2f tested_ul2f
#define __aeabi_l2d tested_l2d
#define __aeabi_ul2d tested_ul2d
#define __aeabi_f2lz tested_f2lz
#define __aeabi_f2ulz tested_f2ulz
#define __aeabi_d2lz tested_d2lz
#define __aeabi_d2ulz tested_d2ulz
#include "../aeabi.c"

static uint64_t state, checks, failures;

static uint64_t random_value(void)
{
  uint64_t z = state += 0x9E3779B97F4A7C15u;

  z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9u;
  z = (z ^ (z >> 27)) * 0x94D049BB133111EBu;
  return z ^ (z >> 31);
}

static void compare(const char *helper, uint64_t value, const void *expected, const void *actual, size_t size)
{
  checks++;
  if (!memcmp(expected, actual, size))
    return;
  if (failures++ < 20)
    printf("%s(0x%016llx) differs\n", helper, (unsigned long long)value);
}

static void check(uint64_t value)
{
  const int64_t signed_value = (int64_t)value;
  const float unsigned_float = (float)value, signed_float = (float)signed_value, tested_unsigned_float = tested_ul2f(value),
              tested_signed_float = tested_l2f(signed_value);
  const double unsigned_double = (double)value, signed_double = (double)signed_value, tested_unsigned_double = tested_ul2d(value),
               tested_signed_double = tested_l2d(signed_value);

  compare("__aeabi_ul2f", value, &unsigned_float, &tested_unsigned_float, sizeof(float));
  compare("__aeabi_l2f", value, &signed_float, &tested_signed_float, sizeof(float));
  compare("__aeabi_ul2d", value, &unsigned_double, &tested_unsigned_double, sizeof(double));
  compare("__aeabi_l2d", value, &signed_double, &tested_signed_double, sizeof(double));
}

static void check_both_signs(uint64_t value)
{
  check(value);
  check(0 - value);
}

static void check_truncation(uint64_t bits)
{
  const uint32_t float_bits = (uint32_t)bits;
  float f;
  double d;
  int64_t signed_value, tested_signed;
  uint64_t unsigned_value, tested_unsigned;

  memcpy(&f, &float_bits, sizeof(f));
  memcpy(&d, &bits, sizeof(d));
  if (f >= -9223372036854775808.0f && f < 9223372036854775808.0f) {
    signed_value = (int64_t)f;
    tested_signed = tested_f2lz(f);
    compare("__aeabi_f2lz", float_bits, &signed_value, &tested_signed, sizeof(int64_t));
  }
  if (f > -1.0f && f < 18446744073709551616.0f) {
    unsigned_value = (uint64_t)f;
    tested_unsigned = tested_f2ulz(f);
    compare("__aeabi_f2ulz", float_bits, &unsigned_value, &tested_unsigned, sizeof(uint64_t));
  }
  if (d >= -9223372036854775808.0 && d < 9223372036854775808.0) {
    signed_value = (int64_t)d;
    tested_signed = tested_d2lz(d);
    compare("__aeabi_d2lz", bits, &signed_value, &tested_signed, sizeof(int64_t));
  }
  if (d > -1.0 && d < 18446744073709551616.0) {
    unsigned_value = (uint64_t)d;
    tested_unsigned = tested_d2ulz(d);
    compare("__aeabi_d2ulz", bits, &unsigned_value, &tested_unsigned, sizeof(uint64_t));
  }
}

static void check_truncations(void)
{
  uint64_t i, exponent;

  for (exponent = 0; exponent < 2048; exponent++) {
    check_truncation(exponent << 52);
    check_truncation((exponent << 52) | 1);
    check_truncation((exponent << 52) | (((uint64_t)1 << 52) - 1));
    check_truncation((exponent | 2048) << 52);
    if (exponent < 256) {
      check_truncation(exponent << 23);
      check_truncation((exponent << 23) | 1);
      check_truncation((exponent << 23) | ((1u << 23) - 1));
      check_truncation((exponent | 256) << 23);
    }
  }
  for (i = 0; i < ((uint64_t)1 << 20); i++) {
    check_truncation(random_value());
    check_truncation(random_value() & 0xFFFFFFFFu);
  }
}

static void check_saturation(void)
{
  const float floats[] = {NAN, -NAN, INFINITY, -INFINITY};
  const double doubles[] = {NAN, -NAN, INFINITY, -INFINITY};
  const int64_t signed_values[] = {0, 0, INT64_MAX, INT64_MIN};
  const uint64_t unsigned_values[] = {0, 0, UINT64_MAX, 0};
  uint32_t i, float_bits;
  uint64_t double_bits, tested_unsigned;
  int64_t tested_signed;

  for (i = 0; i < sizeof(floats) / sizeof(floats[0]); i++) {
    memcpy(&float_bits, &floats[i], sizeof(float_bits));
    memcpy(&double_bits, &doubles[i], sizeof(double_bits));
    tested_signed = tested_f2lz(floats[i]);
    compare("__aeabi_f2lz", float_bits, &signed_values[i], &tested_signed, sizeof(int64_t));
    tested_unsigned = tested_f2ulz(floats[i]);
    compare("__aeabi_f2ulz", float_bits, &unsigned_values[i], &tested_unsigned, sizeof(uint64_t));
    tested_signed = tested_d2lz(doubles[i]);
    compare("__aeabi_d2lz", double_bits, &signed_values[i], &tested_signed, sizeof(int64_t));
    tested_unsigned = tested_d2ulz(doubles[i]);
    compare("__aeabi_d2ulz", double_bits, &unsigned_values[i], &tested_unsigned, sizeof(uint64_t));
  }
}

static void check_rounding(uint32_t digits)
{
  const uint64_t kept[] = {(uint64_t)1 << (digits - 1), ((uint64_t)1 << (digits - 1)) + 1, ((uint64_t)1 << digits) - 2, ((uint64_t)1 << digits) - 1};
  uint32_t length, shift, k;
  uint64_t half;

  for (length = digits + 1; length <= 64; length++) {
    shift = length - digits;
    half = (uint64_t)1 << (shift - 1);
    for (k = 0; k < sizeof(kept) / sizeof(kept[0]); k++) {
      const uint64_t rests[] = {0, 1, half - 1, half, half + 1, 2 * half - 1};
      uint32_t r;

      for (r = 0; r < sizeof(rests) / sizeof(rests[0]); r++)
        check_both_signs((kept[k] << shift) + rests[r]);
    }
  }
}

int main(void)
{
  uint32_t bit;
  uint64_t i;

  for (bit = 0; bit < 64; bit++) {
    check_both_signs(((uint64_t)1 << bit) - 1);
    check_both_signs((uint64_t)1 << bit);
    check_both_signs(((uint64_t)1 << bit) + 1);
  }
  check_rounding(24);
  check_rounding(53);
  for (i = 0; i < ((uint64_t)1 << 20); i++)
    check_both_signs(random_value() >> (random_value() & 63));
  check_truncations();
  check_saturation();
  printf("%llu conversions of aeabi.c compared, %llu differ\n", (unsigned long long)checks, (unsigned long long)failures);
  return failures != 0;
}
