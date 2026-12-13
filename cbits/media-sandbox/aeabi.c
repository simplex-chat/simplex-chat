#include <stdint.h>
#include <string.h>

#if defined(__ARM_EABI__)
#define HELPER __attribute__((weak, visibility("hidden"), pcs("aapcs")))

static uint32_t bit_length(uint64_t value)
{
  const uint32_t high = (uint32_t)(value >> 32), low = (uint32_t)value;

  return high ? 64 - (uint32_t)__builtin_clz(high) : low ? 32 - (uint32_t)__builtin_clz(low) : 0;
}

static uint64_t rounded_bits(uint64_t magnitude, uint32_t digits, uint32_t bias)
{
  const uint32_t length = bit_length(magnitude);
  uint64_t significand, rest, half, exponent;

  if (length == 0)
    return 0;
  exponent = length - 1 + bias;
  if (length <= digits) {
    significand = magnitude << (digits - length);
  } else {
    significand = magnitude >> (length - digits);
    rest = magnitude - (significand << (length - digits));
    half = (uint64_t)1 << (length - digits - 1);
    significand += rest > half || (rest == half && (significand & 1));
  }
  if (significand >> digits) {
    significand >>= 1;
    exponent++;
  }
  return exponent << (digits - 1) | (significand & (((uint64_t)1 << (digits - 1)) - 1));
}

static float float_of_bits(uint32_t bits)
{
  float value;

  memcpy(&value, &bits, sizeof(value));
  return value;
}

static double double_of_bits(uint64_t bits)
{
  double value;

  memcpy(&value, &bits, sizeof(value));
  return value;
}

static uint64_t magnitude_of(int64_t value)
{
  return value < 0 ? 0 - (uint64_t)value : (uint64_t)value;
}

HELPER float __aeabi_ul2f(uint64_t value)
{
  return float_of_bits((uint32_t)rounded_bits(value, 24, 127));
}

HELPER float __aeabi_l2f(int64_t value)
{
  return float_of_bits((uint32_t)rounded_bits(magnitude_of(value), 24, 127) | (value < 0 ? (uint32_t)1 << 31 : 0));
}

HELPER double __aeabi_ul2d(uint64_t value)
{
  return double_of_bits(rounded_bits(value, 53, 1023));
}

HELPER double __aeabi_l2d(int64_t value)
{
  return double_of_bits(rounded_bits(magnitude_of(value), 53, 1023) | (value < 0 ? (uint64_t)1 << 63 : 0));
}

static uint64_t truncated(uint64_t significand, int32_t exponent, uint32_t digits, uint32_t width, int *overflow)
{
  *overflow = exponent >= (int32_t)width;
  if (exponent < 0 || *overflow)
    return 0;
  return exponent >= (int32_t)digits - 1 ? significand << (exponent - ((int32_t)digits - 1)) : significand >> (((int32_t)digits - 1) - exponent);
}

static int64_t signed_of(uint64_t bits, uint32_t digits, uint32_t exponent_bits)
{
  const uint32_t fraction = digits - 1, maximum = (1u << exponent_bits) - 1, bias = maximum >> 1;
  const uint32_t biased = (uint32_t)(bits >> fraction) & maximum;
  const int negative = (int)(bits >> (fraction + exponent_bits)) & 1;
  const uint64_t significand = (bits & (((uint64_t)1 << fraction) - 1)) | ((uint64_t)1 << fraction);
  int overflow;
  uint64_t magnitude;

  if (biased == maximum && (bits & (((uint64_t)1 << fraction) - 1)))
    return 0;
  magnitude = truncated(significand, (int32_t)biased - (int32_t)bias, digits, 64, &overflow);
  if (overflow || magnitude > ((uint64_t)1 << 63) - (negative ? 0 : 1))
    return negative ? INT64_MIN : INT64_MAX;
  return negative ? (int64_t)(0 - magnitude) : (int64_t)magnitude;
}

static uint64_t unsigned_of(uint64_t bits, uint32_t digits, uint32_t exponent_bits)
{
  const uint32_t fraction = digits - 1, maximum = (1u << exponent_bits) - 1, bias = maximum >> 1;
  const uint32_t biased = (uint32_t)(bits >> fraction) & maximum;
  const uint64_t significand = (bits & (((uint64_t)1 << fraction) - 1)) | ((uint64_t)1 << fraction);
  int overflow;
  uint64_t magnitude;

  if ((bits >> (fraction + exponent_bits)) & 1 || (biased == maximum && (bits & (((uint64_t)1 << fraction) - 1))))
    return 0;
  magnitude = truncated(significand, (int32_t)biased - (int32_t)bias, digits, 64, &overflow);
  return overflow ? UINT64_MAX : magnitude;
}

static uint32_t bits_of_float(float value)
{
  uint32_t bits;

  memcpy(&bits, &value, sizeof(bits));
  return bits;
}

static uint64_t bits_of_double(double value)
{
  uint64_t bits;

  memcpy(&bits, &value, sizeof(bits));
  return bits;
}

HELPER int64_t __aeabi_f2lz(float value)
{
  return signed_of(bits_of_float(value), 24, 8);
}

HELPER uint64_t __aeabi_f2ulz(float value)
{
  return unsigned_of(bits_of_float(value), 24, 8);
}

HELPER int64_t __aeabi_d2lz(double value)
{
  return signed_of(bits_of_double(value), 53, 11);
}

HELPER uint64_t __aeabi_d2ulz(double value)
{
  return unsigned_of(bits_of_double(value), 53, 11);
}
#endif
