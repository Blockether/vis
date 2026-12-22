#include <fstream>
#include <vector>
#include <unordered_map>
#include <stdexcept>
#include <string>
#include <iostream>
using namespace std;
struct Bpe {
  unordered_map<string, int> vocab, special;
  unordered_map<uint64_t, pair<int, int>> rules;
  static uint64_t key(int a, int b) { return uint64_t(a) << 32 | unsigned(b); }
  explicit Bpe(string path = "bpe.bin") {
    ifstream in(path, ios::binary);
    auto num = [&]() {
      unsigned i;
      if (!in.read((char *)&i, 4) || i > 1000000)
        throw runtime_error("invalid BPE");
      return int(i);
    };
    for (auto m : {&vocab, &special}) {
      int n = num();
      for (int i = 0; i < n; i++) {
        string s(num(), 0);
        if (s.empty() || !in.read(s.data(), s.size()))
          throw runtime_error("invalid token");
        int id = num();
        m->emplace(s, id);
      }
    }
    int n = num();
    for (int i = 0; i < n; i++) {
      int a = num(), b = num(), c = num();
      rules.emplace(key(a, b), make_pair(i, c));
    }
  }
  vector<int> encode(const string &text) const {
    if (text.size() > 8192 + 1025)
      throw runtime_error("input too long");
    vector<int> out, tmp;
    auto flush = [&]() {
      while (tmp.size() > 1) {
        int rank = 1000001, at = -1, next = 0;
        for (size_t j = 1; j < tmp.size(); j++) {
          auto it = rules.find(key(tmp[j - 1], tmp[j]));
          if (it != rules.end() && it->second.first < rank) {
            rank = it->second.first;
            at = j;
            next = it->second.second;
          }
        }
        if (at < 0)
          break;
        tmp[at - 1] = next;
        tmp.erase(tmp.begin() + at);
      }
      out.insert(out.end(), tmp.begin(), tmp.end());
      tmp.clear();
    };
    for (size_t i = 0; i < text.size();) {
      size_t len = 0;
      int id = -1;
      for (const auto &[s, n] : special)
        if (s.size() > len && text.compare(i, s.size(), s) == 0) {
          len = s.size();
          id = n;
        }
      if (len) {
        flush();
        out.push_back(id);
        i += len;
        continue;
      }
      if (tmp.empty())
        tmp.push_back(vocab.at("▁"));
      size_t start = i++;
      while (i < text.size() && (text[i] & 0xc0) == 0x80)
        i++;
      auto s = text.substr(start, i - start);
      if (s == " ")
        s = "▁";
      if (vocab.contains(s))
        tmp.push_back(vocab.at(s));
      else
        for (unsigned char c : s) {
          char b[7];
          snprintf(b, sizeof b, "<0x%02X>", c);
          tmp.push_back(vocab.at(b));
        }
    }
    flush();
    return out;
  }
};
