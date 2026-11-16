// The browser half of ``SomeGraphs.NumberTexts``: ``numberText``, ``percentText`` and ``scientificText`` give the same
// text as ``number_text``, ``percent_text`` and ``scientific_text`` for the same value. An absent keyword is ``null``.
// Both halves round the exact binary value of the number with the same integer arithmetic.

// The separator of the groups of digits: a narrow no-break space, the SI digit group separator.
const NUMBER_DIGITS_SEPARATOR = " ";

function numberExactParts(value) {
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

function numberRoundScaled(value, decimals) {
  // The (finite) ``value`` times ``10 ** decimals``, rounded to an integer (a ``BigInt``), with ties away from zero.
  const [mantissa, exponent] = numberExactParts(value);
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
  const isNegative = numerator < 0n;
  const magnitude = isNegative ? -numerator : numerator;
  let rounded = magnitude / denominator;
  if (2n * (magnitude % denominator) >= denominator) {
    rounded += 1n;
  }
  return isNegative ? -rounded : rounded;
}

function numberPlacePoint(scaled, decimals) {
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

function numberSeparateDigits(text) {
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

function numberSpecialText(value) {
  // The text of a ``value`` which isn't finite, or ``null`` for a finite one.
  if (Number.isNaN(value)) {
    return "NaN";
  }
  if (!Number.isFinite(value)) {
    return value > 0 ? "Inf" : "-Inf";
  }
  return null;
}

function numberDigitsDecimals(value, digits) {
  // The ``decimals`` for which the ``value`` times ``10 ** decimals``, rounded, has exactly ``digits`` digits (a
  // nonzero, finite ``value``). A floating estimate is corrected exactly, so it can't change the result.
  let decimals = digits - 1 - Math.floor(Math.log10(Math.abs(value)));
  for (;;) {
    const scaled = numberRoundScaled(value, decimals);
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

function numberText(value, digits, sigdigits, separated) {
  const special = numberSpecialText(value);
  if (special !== null) {
    return special;
  }
  let text;
  if (digits !== null) {
    text = numberPlacePoint(numberRoundScaled(value, digits), digits);
  } else if (value === 0) {
    text = numberPlacePoint(0n, sigdigits - 1);
  } else {
    const decimals = numberDigitsDecimals(value, sigdigits);
    text = numberPlacePoint(numberRoundScaled(value, decimals), decimals);
  }
  return separated ? numberSeparateDigits(text) : text;
}

function percentText(value, digits, sigdigits, separated) {
  const special = numberSpecialText(value);
  return special !== null ? special : `${numberText(100 * value, digits, sigdigits, separated)}%`;
}

function scientificText(value, digits, separated) {
  const special = numberSpecialText(value);
  if (special !== null) {
    return special;
  }
  let scaled = 0n;
  let power = 0;
  if (value !== 0) {
    const decimals = numberDigitsDecimals(value, digits + 1);
    scaled = numberRoundScaled(value, decimals);
    power = digits - decimals;
  }
  const mantissa = numberPlacePoint(scaled, digits);
  const exponent = `${power < 0 ? "-" : "+"}${String(Math.abs(power)).padStart(2, "0")}`;
  return `${separated ? numberSeparateDigits(mantissa) : mantissa}e${exponent}`;
}
