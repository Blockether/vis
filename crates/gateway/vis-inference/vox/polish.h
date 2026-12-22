#pragma once
#import <Foundation/Foundation.h>
#include <chrono>
#include <string>

namespace polish {
using std::string;

inline string join(string a, const string &b) {
  if (a.empty()) return b;
  return b.empty() ? a : a + " " + b;
}

struct Forms {
  const char *one, *few, *many;
  const char *forCount(unsigned n) const {
    if (n == 1) return one;
    return n % 10 >= 2 && n % 10 <= 4 && (n / 10) % 10 != 1 ? few : many;
  }
};

inline string cardinal(unsigned n) {
  static const char *small[] = {
      "zero", "jeden", "dwa", "trzy", "cztery", "pięć", "sześć", "siedem",
      "osiem", "dziewięć", "dziesięć", "jedenaście", "dwanaście", "trzynaście",
      "czternaście", "piętnaście", "szesnaście", "siedemnaście", "osiemnaście",
      "dziewiętnaście"};
  static const char *tens[] = {"", "", "dwadzieścia", "trzydzieści",
      "czterdzieści", "pięćdziesiąt", "sześćdziesiąt", "siedemdziesiąt",
      "osiemdziesiąt", "dziewięćdziesiąt"};
  static const char *hundreds[] = {"", "sto", "dwieście", "trzysta",
      "czterysta", "pięćset", "sześćset", "siedemset", "osiemset", "dziewięćset"};
  if (n < 20) return small[n];
  if (n < 100) return join(tens[n / 10], n % 10 ? small[n % 10] : "");
  if (n < 1000)
    return join(hundreds[n / 100], n % 100 ? cardinal(n % 100) : "");
  unsigned scale = n >= 1000000 ? 1000000 : 1000;
  Forms unit = scale == 1000 ? Forms{"tysiąc", "tysiące", "tysięcy"}
                             : Forms{"milion", "miliony", "milionów"};
  unsigned count = n / scale;
  return join(join(count == 1 ? "" : cardinal(count), unit.forCount(count)),
              n % scale ? cardinal(n % scale) : "");
}

// Dates after verbs like "odbędzie się" take the genitive.
inline string ordinal(unsigned n) {
  static const char *small[] = {
      "", "pierwszego", "drugiego", "trzeciego", "czwartego", "piątego",
      "szóstego", "siódmego", "ósmego", "dziewiątego", "dziesiątego",
      "jedenastego", "dwunastego", "trzynastego", "czternastego", "piętnastego",
      "szesnastego", "siedemnastego", "osiemnastego", "dziewiętnastego"};
  static const char *tens[] = {"", "", "dwudziestego", "trzydziestego",
      "czterdziestego", "pięćdziesiątego", "sześćdziesiątego", "siedemdziesiątego",
      "osiemdziesiątego", "dziewięćdziesiątego"};
  static const char *hundreds[] = {"", "setnego", "dwusetnego", "trzysetnego",
      "czterechsetnego", "pięćsetnego", "sześćsetnego", "siedemsetnego",
      "osiemsetnego", "dziewięćsetnego"};
  if (n < 20) return small[n];
  if (n < 100) return join(tens[n / 10], small[n % 10]);
  if (n % 100) return join(cardinal(n - n % 100), ordinal(n % 100));
  if (n % 1000) return join(cardinal(n - n % 1000), hundreds[n / 100 % 10]);
  return n == 2000 ? "dwutysięcznego" : "tysięcznego";
}

inline string date(int y, unsigned m, unsigned d) {
  static const char *months[] = {"", "stycznia", "lutego", "marca", "kwietnia",
      "maja", "czerwca", "lipca", "sierpnia", "września", "października",
      "listopada", "grudnia"};
  using namespace std::chrono;
  if (!year_month_day{year{y}, month{m}, day{d}}.ok()) return {};
  return ordinal(d) + " " + months[m] + " " + ordinal(y) + " roku";
}

inline string amount(string number, string fraction, const string &unit) {
  unsigned n = 0;
  for (char c : number)
    if (c >= '0' && c <= '9') n = n * 10 + unsigned(c - '0');
  if (unit == "%") {
    if (fraction == "5" || fraction == "50") return n ? cardinal(n) + " i pół procent" : "pół procent";
    string result = cardinal(n);
    if (!fraction.empty()) {
      result += " przecinek";
      for (char c : fraction) result += " " + cardinal(c - '0');
    }
    return result + " procent";
  }
  Forms major{"złoty", "złote", "złotych"}, minor{"grosz", "grosze", "groszy"};
  if (unit == "EUR" || unit == "€" || unit == "USD") {
    major = unit == "USD" ? Forms{"dolar", "dolary", "dolarów"}
                          : Forms{"euro", "euro", "euro"};
    minor = {"cent", "centy", "centów"};
  }
  unsigned cents = fraction.empty() ? 0 : unsigned(std::stoi(fraction));
  if (fraction.size() == 1) cents *= 10;
  string result;
  if (n || !cents) result = join(cardinal(n), major.forCount(n));
  if (cents) result = join(n ? result + " i" : "", join(cardinal(cents), minor.forCount(cents)));
  return result;
}
} // namespace polish

inline std::string speakPolish(const std::string &text) {
  if (text.find_first_of("0123456789") == std::string::npos) return text;
  @autoreleasepool {
    // Match complete tokens only. Skip URLs, identifiers and partial decimals.
    static NSRegularExpression *pattern = [NSRegularExpression
        regularExpressionWithPattern:
            @"https?://\\S+|(?<![\\p{L}\\p{N}_/+-])(?<![0-9][.,])(?:"
             "([0-9]{1,2})([./-])([0-9]{1,2})\\2([12][0-9]{3})"
             "|([12][0-9]{3})-([0-9]{2})-([0-9]{2})"
             "|([-−]?)([0-9]{1,3}(?:[ .\\x{a0}\\x{202f}][0-9]{3}){1,2}|[0-9]{1,9})"
             "(?:[,.]([0-9]{1,2}))?\\h*(zł|PLN|EUR|USD|€|%))"
             "(?![\\p{L}\\p{N}_/]|[.,-][0-9])"
        options:0 error:nil];
    NSString *input = [[NSString alloc] initWithBytes:text.data() length:text.size()
                                           encoding:NSUTF8StringEncoding];
    if (!input || !pattern) return text;
    NSMutableString *out = [input mutableCopy];
    auto matches = [pattern matchesInString:input options:0 range:NSMakeRange(0, input.length)];
    for (NSTextCheckingResult *hit in matches.reverseObjectEnumerator) {
      auto part = [&](NSUInteger i) -> std::string {
        NSRange r = [hit rangeAtIndex:i];
        if (r.location == NSNotFound) return {};
        return [input substringWithRange:r].UTF8String;
      };
      std::string word;
      NSRange range = hit.range;
      if (!part(9).empty()) {
        word = polish::amount(part(9), part(10), part(11));
        if (!part(8).empty()) word = "minus " + word;
      } else {
        if (!part(1).empty())
          word = polish::date(std::stoi(part(4)), std::stoi(part(3)), std::stoi(part(1)));
        else if (!part(5).empty())
          word = polish::date(std::stoi(part(5)), std::stoi(part(6)), std::stoi(part(7)));
        if (word.empty()) continue;
        NSString *suffix = [input substringFromIndex:NSMaxRange(range)];
        NSRange year = [suffix rangeOfString:@"^\\h+(?:roku\\b|r\\.)"
                                     options:NSRegularExpressionSearch];
        if (year.location != NSNotFound) {
          range.length += year.length;
          if (NSMaxRange(range) == input.length && [input hasSuffix:@"."]) word += ".";
        }
      }
      [out replaceCharactersInRange:range withString:[NSString stringWithUTF8String:word.c_str()]];
    }
    return std::string(out.UTF8String);
  }
}
