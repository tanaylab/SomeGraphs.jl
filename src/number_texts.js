// The browser half of ``SomeGraphs.NumberTexts``: ``number_text``, ``percent_text`` and ``scientific_text`` give the
// same text as the Julia functions of the same names for the same value. An absent keyword is ``null``. Both halves
// round the exact binary value of the number with the same integer arithmetic.

// The separator of the groups of digits: a narrow no-break space, the SI digit group separator.
const NUMBER_DIGITS_SEPARATOR = "\u{202F}";

function number_exact_parts(value) {
  // The integer ``mantissa`` and ``exponent`` (a ``BigInt`` and a number) whose ``mantissa * 2 ** exponent`` is exactly
  // the (finite) ``value``.
  const view = new DataView(new ArrayBuffer(8));
  view.setFloat64(0, value);
  const high = view.getUint32(0);
  const low = view.getUint32(4);
  const biased = (high >>> 20) & 0x7ff;
  let mantissa = (BigInt(high & 0xfffff) << 32n) | BigInt(low);
  let exponent = -1074;
  if (biased !== 0) {
    mantissa |= 1n << 52n;
    exponent = biased - 1075;
  }
  return [high >>> 31 ? -mantissa : mantissa, exponent];
}

function number_round_scaled(value, decimals) {
  // The (finite) ``value`` times ``10 ** decimals``, rounded to an integer (a ``BigInt``), with ties away from zero.
  const [mantissa, exponent] = number_exact_parts(value);
  let numerator = mantissa;
  let denominator = 1n;
  if (decimals >= 0) {
    numerator *= 10n ** BigInt(decimals);
  } else {
    denominator *= 10n ** BigInt(-decimals);
  }
  if (exponent >= 0) {
    numerator *= 2n ** BigInt(exponent);
  } else {
    denominator *= 2n ** BigInt(-exponent);
  }
  const is_negative = numerator < 0n;
  const magnitude = is_negative ? -numerator : numerator;
  let rounded = magnitude / denominator;
  if (2n * (magnitude % denominator) >= denominator) {
    rounded += 1n;
  }
  return is_negative ? -rounded : rounded;
}

function number_place_point(scaled, decimals) {
  // The text of ``scaled * 10 ** -decimals``: a point before the last ``decimals`` digits, or trailing zeros if
  // ``decimals`` is negative. A zero has no sign.
  const sign = scaled < 0n ? "-" : "";
  let digits = (scaled < 0n ? -scaled : scaled).toString();
  if (decimals <= 0) {
    return sign + (digits === "0" ? digits : digits + "0".repeat(-decimals));
  }
  digits = digits.padStart(decimals + 1, "0");
  return `${sign}${digits.slice(0, -decimals)}.${digits.slice(-decimals)}`;
}

function number_separate_digits(text) {
  // The ``text`` of a number, with its digits grouped by 3 on both sides of the decimal point: the integer digits from
  // the right, and the fraction digits from the left. What follows them (an exponent, a percent sign) is left as is.
  const parts = /^([+-]?)([0-9]+)(?:\.([0-9]+))?(.*)$/s.exec(text);
  if (!parts) {
    return text;
  }
  const [, sign, integer, fraction, rest] = parts;
  const grouped = integer.replace(/(?<=[0-9])(?=(?:[0-9]{3})+$)/g, NUMBER_DIGITS_SEPARATOR);
  if (fraction === undefined) {
    return `${sign}${grouped}${rest}`;
  }
  return `${sign}${grouped}.${fraction.match(/.{1,3}/g).join(NUMBER_DIGITS_SEPARATOR)}${rest}`;
}

function number_special_text(value) {
  // The text of a ``value`` which isn't finite, or ``null`` for a finite one.
  if (Number.isNaN(value)) {
    return "NaN";
  }
  if (!Number.isFinite(value)) {
    return value > 0 ? "Inf" : "-Inf";
  }
  return null;
}

function number_digits_decimals(value, digits) {
  // The ``decimals`` for which the ``value`` times ``10 ** decimals``, rounded, has exactly ``digits`` digits (a
  // nonzero, finite ``value``). A floating estimate is corrected exactly, so it can't change the result.
  let decimals = digits - 1 - Math.floor(Math.log10(Math.abs(value)));
  for (;;) {
    const scaled = number_round_scaled(value, decimals);
    const magnitude = scaled < 0n ? -scaled : scaled;
    if (magnitude >= 10n ** BigInt(digits)) {
      decimals -= 1;
    } else if (magnitude < 10n ** BigInt(digits - 1)) {
      decimals += 1;
    } else {
      return decimals;
    }
  }
}

function number_text(value, digits, sigdigits, separated) {
  const special = number_special_text(value);
  if (special !== null) {
    return special;
  }
  let text;
  if (digits !== null) {
    text = number_place_point(number_round_scaled(value, digits), digits);
  } else if (value === 0) {
    text = number_place_point(0n, sigdigits - 1);
  } else {
    const decimals = number_digits_decimals(value, sigdigits);
    text = number_place_point(number_round_scaled(value, decimals), decimals);
  }
  return separated ? number_separate_digits(text) : text;
}

function percent_text(value, digits, sigdigits, separated) {
  const special = number_special_text(value);
  return special !== null ? special : `${number_text(100 * value, digits, sigdigits, separated)}%`;
}

function scientific_text(value, digits, separated) {
  const special = number_special_text(value);
  if (special !== null) {
    return special;
  }
  let scaled = 0n;
  let power = 0;
  if (value !== 0) {
    const decimals = number_digits_decimals(value, digits + 1);
    scaled = number_round_scaled(value, decimals);
    power = digits - decimals;
  }
  const mantissa = number_place_point(scaled, digits);
  const exponent = `${power < 0 ? "-" : "+"}${String(Math.abs(power)).padStart(2, "0")}`;
  return `${separated ? number_separate_digits(mantissa) : mantissa}e${exponent}`;
}
