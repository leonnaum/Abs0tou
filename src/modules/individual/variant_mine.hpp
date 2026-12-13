#pragma once
#include <codecvt>
#include <locale>
#include <string>
#include <string_view>
#include <map>
#include <stdexcept>
#include "../../json.hpp"

// Вход, проверка и ответ индивидуального варианта по шифру Цезаря.
namespace TaskVariant {
struct Input {
    std::string algorithm, operation, text, error;
    int shift = 0;
    std::string alphabet = "latin";
};
struct Output {
    std::string result;
    std::string encoding;
    size_t bytes = 0;
};

inline bool utf8(const std::string& s) {
    for (size_t i=0; i<s.size();) {
        unsigned char c=s[i++]; unsigned cp=0; int n=0;
        if (c<128) continue;
        if (c>=0xC2 && c<=0xDF) { cp=c&31; n=1; }
        else if (c>=0xE0 && c<=0xEF) { cp=c&15; n=2; }
        else if (c>=0xF0 && c<=0xF4) { cp=c&7; n=3; }
        else return false;
        int count=n;
        while(n--) {
            if(i>=s.size()) return false;
            unsigned char b=s[i++];
            if((b&0xC0)!=0x80) return false;
            cp=(cp<<6)|(b&63);
        }
        if((count==1 && cp<128)||(count==2 && cp<2048)||
           (count==3 && cp<65536)||cp>0x10FFFF||
           (cp>=0xD800 && cp<=0xDFFF)) return false;
    }
    return true;
}
inline void append_utf8(std::string& s, unsigned cp) {
    if(cp<128) s+=char(cp);
    else if(cp<2048) { s+=char(0xC0|(cp>>6)); s+=char(0x80|(cp&63)); }
    else if(cp<65536) {
        s+=char(0xE0|(cp>>12)); s+=char(0x80|((cp>>6)&63)); s+=char(0x80|(cp&63));
    } else {
        s+=char(0xF0|(cp>>18)); s+=char(0x80|((cp>>12)&63));
        s+=char(0x80|((cp>>6)&63)); s+=char(0x80|(cp&63));
    }
}
inline int hex_digit(char c) {
    if(c>='0'&&c<='9') return c-'0';
    if(c>='a'&&c<='f') return c-'a'+10;
    if(c>='A'&&c<='F') return c-'A'+10;
    return -1;
}
class Parser {
    const std::string& s; size_t p=0;
    void fail() { throw std::runtime_error("invalid JSON object"); }
    void ws() { while(p<s.size() && (s[p]==' '||s[p]=='\t'||s[p]=='\r'||s[p]=='\n')) ++p; }
    unsigned code() {
        unsigned c=0;
        for(int i=0;i<4;++i) {
            if(p==s.size()||hex_digit(s[p])<0) fail();
            c=c*16+hex_digit(s[p++]);
        }
        return c;
    }
    std::string str() {
        if(p==s.size()||s[p++]!='"') fail();
        std::string out;
        while(p<s.size()) {
            unsigned char c=s[p++];
            if(c=='"') { if(!utf8(out)) fail(); return out; }
            if(c<32) fail();
            if(c!='\\') { out+=char(c); continue; }
            if(p==s.size()) fail();
            char e=s[p++];
            switch(e) {
                case '"': out+='"'; break; case '\\': out+='\\'; break;
                case '/': out+='/'; break; case 'b': out+='\b'; break;
                case 'f': out+='\f'; break; case 'n': out+='\n'; break;
                case 'r': out+='\r'; break; case 't': out+='\t'; break;
                case 'u': {
                    unsigned cp=code();
                    if(cp>=0xD800&&cp<=0xDBFF) {
                        if(p+2>s.size()||s[p++]!='\\'||s[p++]!='u') fail();
                        unsigned low=code(); if(low<0xDC00||low>0xDFFF) fail();
                        cp=0x10000+((cp-0xD800)<<10)+(low-0xDC00);
                    } else if(cp>=0xDC00&&cp<=0xDFFF) fail();
                    append_utf8(out,cp); break;
                }
                default: fail();
            }
        }
        fail(); return {};
    }
public:
    explicit Parser(const std::string& body):s(body) {}
    std::map<std::string,std::pair<std::string,bool>> read() {
        std::map<std::string,std::pair<std::string,bool>> m;
        ws(); if(p==s.size()||s[p++]!='{') fail(); ws();
        if(p<s.size()&&s[p]=='}') ++p;
        else while(true) {
            ws(); auto k=str(); ws(); if(p==s.size()||s[p++]!=':') fail(); ws();
            bool quoted=p<s.size()&&s[p]=='"'; std::string v;
            if(quoted) v=str();
            else {
                size_t start=p; if(p<s.size()&&s[p]=='-') ++p;
                if(p==s.size()||s[p]<'0'||s[p]>'9') fail();
                if(s[p]=='0') ++p;
                else while(p<s.size()&&s[p]>='0'&&s[p]<='9') ++p;
                v=s.substr(start,p-start);
            }
            if(!m.emplace(k,std::make_pair(v,quoted)).second) fail();
            ws(); if(p==s.size()) fail(); char sep=s[p++];
            if(sep=='}') break; if(sep!=',') fail();
        }
        ws(); if(p!=s.size()) fail(); return m;
    }
};
// Разбираем поля запроса. При ошибке сохраняем причину для validate().
inline Input parse(const std::string& body) {
    Input in;
    try {
        auto m=Parser(body).read();
        for(auto& kv:m)
            if(kv.first!="algorithm"&&kv.first!="operation"&&kv.first!="text"&&
               kv.first!="alphabet"&&kv.first!="shift") throw std::runtime_error("unknown field");
        auto get=[&](const std::string& k) {
            if(!m.count(k)||!m.at(k).second) throw std::runtime_error("required string: "+k);
            return m.at(k).first;
        };
        if (m.count("alphabet")) in.alphabet=get("alphabet");
        in.algorithm=get("algorithm"); in.operation=get("operation"); in.text=get("text");
        if(in.algorithm=="caesar") {
            if(!m.count("shift")||m.at("shift").second) throw std::runtime_error("required integer: shift");
            in.shift=std::stoi(m.at("shift").first);
        }
    } catch(const std::exception& e) { in.error=e.what(); }
    return in;
}
// Пустая строка означает, что запрос готов к выполнению.
inline std::string validate(const Input& in) {
    if (!in.error.empty()) return in.error;
    if (in.algorithm != "caesar") return "algorithm must be caesar";
    if (in.operation != "encrypt" && in.operation != "decrypt")
        return "operation must be encrypt or decrypt";
    if (in.text.empty() || in.text.size() > 8192)
        return "text must contain 1..8192 UTF-8 bytes";
    if (in.alphabet != "latin" && in.alphabet != "russian")
        return "alphabet must be latin or russian";
    int max_shift = in.alphabet == "russian" ? 32 : 25;
    if (in.shift < 0 || in.shift > max_shift)
        return "shift must be in [0," + std::to_string(max_shift) + "]";
    return {};
}
// Преобразуем UTF-8 в последовательность символов, чтобы сдвигать буквы целиком.
inline std::string caesar(const std::string& text, int shift,
                          bool decrypt, const std::string& alphabet) {
    std::wstring_convert<std::codecvt_utf8<char32_t>, char32_t> utf8;
    auto letters = utf8.from_bytes(text);
    std::u32string_view lower = alphabet == "russian"
        ? U"абвгдеёжзийклмнопрстуфхцчшщъыьэюя"
        : U"abcdefghijklmnopqrstuvwxyz";
    std::u32string_view upper = alphabet == "russian"
        ? U"АБВГДЕЁЖЗИЙКЛМНОПРСТУФХЦЧШЩЪЫЬЭЮЯ"
        : U"ABCDEFGHIJKLMNOPQRSTUVWXYZ";
    const auto alphabet_size = lower.size();
    const auto offset = decrypt ? alphabet_size - shift : shift;
    for (char32_t& letter : letters) {
        const auto lower_pos = lower.find(letter);
        if (lower_pos != std::u32string_view::npos) {
            letter = lower[(lower_pos + offset) % alphabet_size];
            continue;
        }
        const auto upper_pos = upper.find(letter);
        if (upper_pos != std::u32string_view::npos) {
            letter = upper[(upper_pos + offset) % alphabet_size];
        }
    }
    return utf8.to_bytes(letters);
}

inline Output calculate(const Input& in) {
    Output out;
    out.result = caesar(in.text, in.shift, in.operation == "decrypt", in.alphabet);
    out.encoding = "utf-8";
    out.bytes = out.result.size();
    return out;
}
inline std::string to_json(const Output& out) {
    JObj response;
    response.str("result", out.result);
    response.str("encoding", out.encoding);
    response.int_("output_bytes", static_cast<long long>(out.bytes));
    return response.str();
}
}
