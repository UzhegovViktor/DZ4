#include <cstdint>
#include <iostream>
#include <vector>
#include <cstdint>
#include <cassert>
#include <algorithm>
#include <cmath>


class BCD {
public:
  BCD(double x, int precision = 5) {
    is_negative = false;
    if (x < 0) {
      is_negative = true;
      x *= -1;
    }
    if (x > 1e10) {
      throw std::runtime_error("Big Number!");
    }

    int decimal = std::floor(x);
    double fraction = x - decimal;
    while (decimal > 0) {
      digits.push_back(decimal % 10);
      decimal /= 10;
    }
    if (digits.size() == 0) {
      digits.push_back(0);
    }
    std::reverse(digits.begin(), digits.end());
    for (int i = 0; i < precision; ++i) {
      fraction *= 10;
      digits.push_back(static_cast<int>(std::floor(fraction)) % 10);
      fraction -= std::floor(fraction);
    }
    fraction_size = precision;
  }
  
  BCD(const BCD& other) = default;
  
  BCD(const std::string& str) {
    fraction_size = 0;
    is_negative = false;

    int pos = 0;
    int n = str.size();
    if (str[pos] == '+' || str[pos] == '-') {
      is_negative = (str[pos] == '-');
      ++pos;
    }

    bool seen_digit = false;
    bool seen_dot = false;
    for (; pos < n; ++pos) {
      char c = str[pos];
      if (std::isdigit(c)) {
        digits.push_back(c - '0');
        seen_digit = true;
        if (seen_dot) {
          ++fraction_size;
        }
      }
      else if (c == '.' && !seen_dot) {
        seen_dot = true;
      }
      else {
        throw std::runtime_error("Invalid BCD string format");
      }
    }

    if (!seen_digit) { 
      throw std::runtime_error("No digits in BCD string");
    }
    if (!seen_dot) {
      fraction_size = 0;
    }
    Normalize();
    
    CheckForIntRange();
  }
  
  BCD(BCD& other) = default;
  
  BCD& operator=(const BCD& other) = default;

public:
  BCD& operator+=(const BCD& other_input) {
    int new_precision = std::min(other_input.fraction_size, fraction_size) - 1;
    Sum(other_input);
    UpdatePrecision(new_precision);
    CheckForIntRange();
    return *this;
  }
  
  BCD& operator-=(const BCD& other) {
    is_negative = !is_negative;
    *this += other;
    is_negative = !is_negative;
    return *this;
  }
  
  BCD& operator*=(const BCD& other) {
    int new_precision = 1;
    int temp = std::max(ABS().Ceil(), other.ABS().Ceil());
    if (temp == 1) {
      new_precision = 0;
    }
    while (temp > 0) {
      ++new_precision;
      temp /= 10;
    }
    std::cout << new_precision << "\n";
    new_precision = std::min(fraction_size, other.fraction_size) - new_precision;
    if (new_precision < 0) {
      new_precision = 0;
    }
    Multiplication(other);
    UpdatePrecision(new_precision);
    CheckForIntRange();
    return *this;
  }

public:
  BCD operator+(const BCD& other) const {
    BCD temp = *this;
    temp += other;
    return temp;
  }
  
  BCD operator-(const BCD& other) const {
    BCD temp = *this;
    temp -= other;
    return temp;
  }
  
  BCD operator*(const BCD& other) const {
    BCD temp = *this;
    temp *= other;
    return temp;
  }

  BCD& operator-() {
    is_negative = !is_negative;
    return *this;
  }

  BCD operator+() {
    return *this;
  }

public:
  bool operator<(const BCD& other) const {
    if (is_negative != other.is_negative) {
      return is_negative;
    }
    if (digits.size() - fraction_size < other.digits.size() - other.fraction_size) {
      return !is_negative;
    }
    if (digits.size() - fraction_size > other.digits.size() - other.fraction_size) {
      return is_negative;
    }

    for (int i = 0; i < std::min(digits.size(), other.digits.size()); ++i) {
      if (digits[i] < other.digits[i]) {
        return !is_negative;
      }
      if (digits[i] > other.digits[i]) {
        return is_negative;
      }
    }
    if (digits.size() >= other.digits.size()) {
      return is_negative;
    }
    return !is_negative;
  }
  
  bool operator>(const BCD& other) const {
    return other < *this;
  }
  
  bool operator==(const BCD& other) const {
    BCD temp = *this - other;
    temp.is_negative = false;
    return temp < BCD(1e-18, 20);
  }
  
  bool operator<=(const BCD& other) const {
    return *this < other || *this == other;
  }
  
  bool operator>=(const BCD& other) const {
    return *this > other || *this == other;
  }
  
  bool operator!=(const BCD& other) const {
    return !(other == *this);
  }

public:
  static BCD IntDivision(int number, int precision) {
    BCD div(1, 0);
    BCD total(0,0);
    while(total.fraction_size < precision + 1) {
      int count = 0;
      while(div >= number) {
        ++count;
        div.Sum(BCD(-number, 0));
      }
      total.digits.push_back(count);
      ++total.fraction_size;
      div.digits.push_back(0);
      std::cout << total << "\n" << div << "\n\n";
    }
    total.ShiftPrecision(-1);
    total.Normalize();
    return total;
  }

  static BCD ComputeE(int precission = 100) {
    BCD total(1, precission* 2);
    BCD factorial(1, 0);
    for (int i = 1; i <= precission*2; ++i) {
      factorial.Multiplication(BCD::IntDivision(i, precission*2));
      factorial.UpdatePrecision(precission*2);
      total.Sum(factorial);
    }
    total.UpdatePrecision(precission);
    return total;
  }

private:
  BCD& Sum(const BCD& other_input) {
    BCD other = other_input;
    int new_fraction_size = std::max(fraction_size, other.fraction_size);
    int new_decimal_size = std::max(digits.size() - fraction_size, other.digits.size() - other.fraction_size) + 1;

    UpdatePrecision(new_fraction_size);
    other.UpdatePrecision(new_fraction_size);
    AddLeadingZeros(new_decimal_size);
    other.AddLeadingZeros(new_decimal_size);

    if (other.is_negative == is_negative) {
      std::int8_t addition = 0;
      for (int iter = digits.size() - 1; iter >= 0; --iter) {
        digits[iter] += addition + other.digits[iter];
        addition = 0;
        if (digits[iter] > 9) {
          addition = 1;
          digits[iter] %= 10;
        }
      }
    } else {
      bool temp1 = false;
      bool temp2 = false;
      std::swap(temp1, is_negative);
      std::swap(temp2, other.is_negative);
      bool is_bigger = other < *this;
      if (!is_bigger) {
        std::swap(temp1, temp2);
        Swap(*this, other);
      }
      std::int8_t addition = 0;
      for (int iter = digits.size() - 1; iter >= 0; --iter) {
        digits[iter] -= addition + other.digits[iter];
        addition = 0;
        if (digits[iter] < 0) {
          addition = 1;
          digits[iter] += 10;
        }
      }
      std::swap(temp1, is_negative);
    }
    Normalize();
    CheckForIntRange();
    return *this;
  }

  BCD& Multiplication(const BCD& other) {
    if (is_negative != other.is_negative) {
      is_negative = !is_negative;
    }
    BCD result(0, 0);
    for (int i = 0; i < other.digits.size(); ++i) {
      if (other.digits[i] == 0) {
        continue;
      }
      BCD temp = DigitMultiplication(other.digits[i]);
      temp.ShiftPrecision(i - (other.digits.size() - other.fraction_size - 1));
      result.Sum(temp);
    }
    result.is_negative = is_negative;
    *this = result;
    return *this;
  }

  BCD DigitMultiplication(int number) {
    BCD result(0, 0);
    result.UpdatePrecision(fraction_size);
    result.AddLeadingZeros(digits.size() - fraction_size);
    int addition = 0;
    for (int i = result.digits.size() - 1; i >= 0; --i) {
      result.digits[i] = digits[i] * number + addition;
      addition = 0;
      if (result.digits[i] > 9) {
        addition = result.digits[i] / 10;
        result.digits[i] %= 10;
      }
    }
    if (addition > 0) {
      result.digits.insert(result.digits.begin(), addition);
    }
    return result;
  }

private:
  BCD ABS() const {
    BCD temp = *this;
    temp.is_negative = false;
    return temp;
  }

  int GetIntegerPart() {
    int result = 0;
    for (int i = 0; i < digits.size() - fraction_size; ++i) {
      result *= 10;
      result += digits[i];
    }
    return result;
  }

  int Floor() {
    int result = GetIntegerPart();
    bool has_fraction = false;
    for (int i = digits.size() - fraction_size; i < digits.size(); ++i) {
      if (digits[i] != 0) {
        has_fraction = true;
        break;
      }
    }
    if (is_negative) {
      result *= -1;
      if (has_fraction) {
        result -= 1;
      }
    }
    return result;
  }

  int Ceil() {
    int result = GetIntegerPart();
    bool has_fraction = false;
    for (int i = digits.size() - fraction_size; i < digits.size(); ++i) {
      if (digits[i] != 0) {
        has_fraction = true;
        break;
      }
    }
    if (!has_fraction) {
      return result;
    }
    if (!is_negative) {
      result += 1;
    } else {
      result *= -1;
    }
    return result;
  }

  int Round() {
    if (fraction_size > 0 && digits[digits.size() - fraction_size] >= 5) {
      return Ceil();
    }
    return Floor();
  }

private:
  void NormalizeDecimal() {
    std::reverse(digits.begin(), digits.end());
    while(digits.back() == 0 && digits.size() - fraction_size > 1) {
      digits.pop_back();
    }
    std::reverse(digits.begin(), digits.end());
  }

  void Normalize() {
    NormalizeDecimal();
  }

  void AddLeadingZeros(int new_decimal_size) {
    std::reverse(digits.begin(), digits.end());
    while(digits.size() - fraction_size < new_decimal_size) {
      digits.push_back(0);
    }
    std::reverse(digits.begin(), digits.end());
  }

  void ShiftPrecision(int shift) {
    if (shift < 0) {
      fraction_size += shift;
      while(fraction_size <= 0) {
        digits.push_back(0);
        ++fraction_size;
      }
    } else {
      fraction_size += shift;
      std::reverse(digits.begin(), digits.end());
      while(digits.size() <= fraction_size) {
        digits.push_back(0);
      }
      std::reverse(digits.begin(), digits.end());
    }
  }

  void UpdatePrecision(int new_precision) {
    if (new_precision < 0) return;
    while (fraction_size > new_precision) {
        int last_digit = digits.back();
        digits.pop_back();
        --fraction_size;
        if (last_digit >= 5) {
            for (int i = digits.size() - 1; i >= 0; --i) {
                digits[i] += 1;
                if (digits[i] <= 9) {
                  break;
                }
                digits[i] %= 10;
            }
        }
    }
    while (fraction_size < new_precision) {
        ++fraction_size;
        digits.push_back(0);
    }
  }
private:
  void CheckForIntRange() {
    if (digits.size() - fraction_size > 10) {
      throw std::runtime_error("Overflow!");
    };
  }
  
  static void Swap(BCD& first, BCD& second) {
    std::swap(first.digits, second.digits);
    std::swap(first.fraction_size, second.fraction_size);
    std::swap(first.is_negative, second.is_negative);
  }

private:
  std::vector<std::int8_t> digits;
  int fraction_size;
  bool is_negative;
  friend std::ostream& operator<<(std::ostream& output, const BCD& num);
};

std::ostream& operator<<(std::ostream& output, const BCD& num) {
  if (num.is_negative) {
    std::cout << "-";
  }
  for (int i = 0; i < num.digits.size(); ++i) {
    if (num.digits.size() - num.fraction_size == i) {
      std::cout << '.';
    }
    output << static_cast<int>(num.digits[i]);
  }
  return output;
}

int main() {
    std::cout << BCD::IntDivision(7, 10);
    return 0;
}
