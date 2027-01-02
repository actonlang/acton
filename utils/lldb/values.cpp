#include "acton.h"

#include <lldb/API/SBStream.h>
#include <lldb/API/SBSymbol.h>
#include <lldb/API/SBTypeCategory.h>
#include <lldb/API/SBTypeNameSpecifier.h>
#include <lldb/API/SBTypeSummary.h>

#include <algorithm>
#include <charconv>
#include <cstdio>
#include <cstring>
#include <map>
#include <sstream>

namespace acton {

using std::runtime_error;
using std::to_string;

string hex(addr_t addr) {
    std::ostringstream s;
    s << "0x" << std::hex << addr;
    return s.str();
}

// Syntax.nameText and CodeGenZig.cqnameStr. Zig DWARF already uses dots,
// whereas the exported symbols and method tables use the C spelling.
string demangle(string name) {
    if (starts(name, "_B_"))
        name.erase(0, 1);
    if (starts(name, "B_"))
        name.erase(0, 2);
    if (starts(name, "$"))
        name.erase(0, 1);
    if (starts(name, "U_"))
        name.erase(0, name.find_first_not_of("0123456789", 2));
    if (ends(name, "G_local"))
        name.resize(name.size() - 7);
    for (size_t i = 0; i + 1 < name.size(); ++i) {
        if (name[i + 1] == '_' && (name[i] == 'Q' || name[i] == 'D' || name[i] == 'G'))
            name.replace(i, 2, ".");
        else if (name[i] == '$')
            name[i] = '.';
    }
    return name;
}

bool hidden(SBValue value) {
    string name = text(value.GetName());
    if (name.empty() || name == "_" || starts(name, "__") || starts(name, "$try") || name == "$return")
        return true;
    // Keep shadowing locals visible.
    if (name[0] == '$')
        name.erase(0, 1);
    return (name.size() >= 2 && name[1] == '_' && string("GEVWNCL").find(name[0]) != string::npos)
        || ends(name, "G_methods") || ends(text(value.GetTypeName()), "G_class");
}

string typeName(SBValue value) {
    static const std::map<string, string> numbers = {
        {"int64_t", "int"}, {"int32_t", "i32"}, {"int16_t", "i16"}, {"int8_t", "i8"},
        {"uint64_t", "u64"}, {"uint32_t", "u32"}, {"uint16_t", "u16"}, {"uint8_t", "u8"},
        {"long", "int"}, {"long long", "int"}, {"int", "i32"}, {"short", "i16"}, {"signed char", "i8"},
        {"unsigned long", "u64"}, {"unsigned long long", "u64"}, {"unsigned int", "u32"},
        {"unsigned short", "u16"}, {"unsigned char", "u8"}, {"double", "float"}, {"_Bool", "bool"},
    };
    string name = text(value.GetTypeName());
    auto num = numbers.find(name);
    if (num != numbers.end())
        return num->second;
    if (name == "$WORD" || name == "WORD" || name == "?*anyopaque")
        return "value";
    if (starts(name, "?*")) {
        name.erase(0, 2);
        if (starts(name, "__builtin__.h."))
            name.erase(0, 14);
        if (starts(name, "builtin.")) {
            auto dot = name.find('.', 8);
            if (dot != string::npos)
                return name.substr(8, dot - 8);
        }
        auto h = name.find(".h.");
        if (h != string::npos)
            name.erase(h, 2);
    }
    return demangle(name);
}

uint64_t number(SBValue value) {
    SBError error;
    auto n = value.GetValueAsUnsigned(error);
    if (!value.IsValid() || error.Fail())
        throw runtime_error("unavailable value");
    return n;
}

uint64_t field(SBValue value, const char *name) {
    return number(value.GetChildMemberWithName(name));
}

Runtime::Runtime(SBTarget target) : target(target), process(target.GetProcess()) {
    if (target.GetAddressByteSize() != 8 || target.GetByteOrder() != eByteOrderLittle)
        throw runtime_error("Acton requires a 64-bit little-endian target");
}

void Runtime::read(addr_t addr, void *data, size_t size) {
    SBError error;
    if (!addr || addr > UINT64_MAX - size || process.ReadMemory(addr, data, size, error) != size || error.Fail())
        throw runtime_error("cannot read " + hex(addr));
}

uint64_t Runtime::word(addr_t addr) {
    uint64_t value;
    read(addr, &value, sizeof(value));
    return value;
}

// An uninitialized Zig local can hold any address. Only trust a pointer
// whose first word is the start of an exported Acton method table.
string Runtime::className(addr_t addr) {
    if (!addr || addr % 8)
        return {};
    return tableName(word(addr));
}

string Runtime::tableName(addr_t cls) {
    auto symbol = target.ResolveLoadAddress(cls).GetSymbol();
    string name = text(symbol.GetName());
    if (!ends(name, "G_methods") || symbol.GetStartAddress().GetLoadAddress(target) != cls)
        return {};
    return name.substr(0, name.size() - 9);
}

bool Runtime::instanceOf(addr_t addr, const string &base) {
    auto cls = word(addr);
    for (unsigned i = 0; cls && i < 64; ++i) {
        auto name = tableName(cls);
        if (name.empty())
            return false;
        if (name == base)
            return true;
        cls = field(object(cls, "$SuperG_class"), "$superclass");
    }
    return false;
}

SBValue Runtime::object(addr_t addr, const string &name) {
    auto type = target.FindFirstType(("struct " + name).c_str());
    if (!type.IsValid() && name.find("Q_") != string::npos)
        type = target.FindFirstType(demangle(name).c_str());
    if (!addr || !type.IsValid() || !type.GetByteSize())
        throw runtime_error("missing debug type for " + name);
    return target.CreateValueFromAddress("object", SBAddress(addr, target), type);
}

// Only emit whole characters when clipping a valid UTF-8 string.
void trimUTF8(string &s, size_t limit) {
    if (s.size() <= limit)
        return;
    while (limit && (s[limit] & 0xc0) == 0x80)
        --limit;
    s.resize(limit);
}

static string quoted(const string &s, bool bytes) {
    string out = bytes ? "b\"" : "\"";
    for (unsigned char c : s) {
        switch (c) {
        case '\\': out += "\\\\"; break;
        case '"': out += "\\\""; break;
        case '\n': out += "\\n"; break;
        case '\r': out += "\\r"; break;
        case '\t': out += "\\t"; break;
        default:
            if (c < 32 || c == 127 || (bytes && c >= 128)) {
                char buf[5];
                snprintf(buf, sizeof(buf), "\\x%02x", c);
                out += buf;
            } else {
                out += c;
            }
        }
    }
    return out + '"';
}

// str.h: a concatenation has two children starting at base instead of
// bytes. Bound both the byte count and node visits, including corrupt trees.
string Runtime::stringValue(addr_t addr, const string &name) {
    const size_t limit = depth ? 80 : 2048;
    string s;
    std::vector<addr_t> todo{addr};
    uint64_t size = 0;
    unsigned visits = 0;
    while (!todo.empty() && s.size() <= limit) {
        if (++visits > 256)
            break;
        auto node = object(todo.back(), name);
        todo.pop_back();
        auto length = field(node, "nbytes");
        if (visits == 1)
            size = length;
        if (!length)
            continue;
        auto data = field(node, name == "B_bytearray" ? "str" : "bytes");
        if (data) {
            auto start = s.size();
            auto n = std::min<uint64_t>(length, limit + 1 - start);
            s.resize(start + n);
            read(data, &s[start], n);
        } else {
            auto left = node.GetChildMemberWithName("base").GetLoadAddress();
            if (left == LLDB_INVALID_ADDRESS)
                throw runtime_error("invalid string node");
            todo.push_back(word(left + 8));
            todo.push_back(word(left));
        }
    }
    if (name == "B_str")
        trimUTF8(s, limit);
    else if (s.size() > limit)
        s.resize(limit);
    bool more = s.size() < size;
    auto result = quoted(s, name != "B_str") + (more ? "..." : "");
    return name == "B_bytearray" ? "bytearray(" + result + ")" : result;
}

// bsdnt stores a signed limb count and little-endian 64-bit limbs. Convert
// 32 bits at a time so that each decimal multiply fits in a uint64_t.
string Runtime::bigint(SBValue value) {
    auto val = value.GetChildMemberWithName("val");
    auto size = int64_t(field(val, "size"));
    if (size < -64 || size > 64)
        return "<bigint too large to display>";
    if (!size)
        return "0";
    std::vector<uint32_t> parts(2 * std::abs(size));
    read(field(val, "n"), parts.data(), parts.size() * sizeof(uint32_t));
    string digits = "0";
    for (auto it = parts.rbegin(); it != parts.rend(); ++it) {
        uint64_t carry = *it;
        for (auto &d : digits) {
            carry += uint64_t(d - '0') << 32;
            d = '0' + carry % 10;
            carry /= 10;
        }
        while (carry) {
            digits += '0' + carry % 10;
            carry /= 10;
        }
    }
    std::reverse(digits.begin(), digits.end());
    return (size < 0 ? "-" : "") + digits;
}

struct Sequence {
    addr_t data;
    uint64_t length;
    unsigned kind;
};

// list.h packs the storage kind in the top three capacity bits.
// tuple.h stores boxed elements inline after the header.
static Sequence sequence(SBValue value, bool tuple) {
    if (tuple) {
        auto size = field(value, "size");
        if (size > INT32_MAX)
            throw runtime_error("invalid tuple size");
        return {value.GetLoadAddress() + value.GetByteSize(), size, 0};
    }
    uint64_t cap = field(value, "capacity");
    Sequence seq{field(value, "data"), field(value, "length"), unsigned(cap >> 61)};
    if (seq.kind > 2 || seq.length > (cap & ((uint64_t(1) << 61) - 1)) ||
        seq.length > (UINT64_MAX - seq.data) / 8 || (seq.length && !seq.data))
        throw runtime_error("invalid list header");
    return seq;
}

static string floating(uint64_t bits) {
    double value;
    std::memcpy(&value, &bits, sizeof(value));
    char buf[64];
    auto written = std::to_chars(buf, buf + sizeof(buf), value, std::chars_format::general);
    string s(buf, written.ptr);
    if (s.find_first_not_of("-0123456789") == string::npos)
        s += ".0";
    return s;
}

string Runtime::collection(addr_t addr, const string &name) {
    if (depth >= 3 || !remaining)
        return "...";
    auto value = object(addr, name);
    bool tuple = name == "B_tuple";
    bool list = name == "B_list";
    bool dict = name == "B_dict";
    string out = tuple ? "(" : list ? "[" : "{";
    unsigned shown = 0;
    ++depth;
    auto append = [&](const string &item) {
        if (shown++)
            out += ", ";
        out += item;
    };
    uint64_t length;
    if (list || tuple) {
        auto seq = sequence(value, tuple);
        length = seq.length;
        while (shown < length && shown < 12 && remaining) {
            --remaining;
            auto bits = word(seq.data + shown * 8);
            append(seq.kind == 1 ? to_string(int64_t(bits)) : seq.kind == 2 ? floating(bits) : describe(bits));
        }
    } else {
        length = field(value, "numelements");
        auto table = field(value, "table");
        if (length && !table)
            throw runtime_error("missing hash table");
        if (length && dict) {
            // hash_table.zig: four header words, size i32 indices, then
            // key/value/hash triples in insertion order. Value 1 is deleted.
            auto size = word(table + 8);
            auto count = word(table + 24);
            if (size < 4 || size > (uint64_t(1) << 48) || (size & (size - 1)) || length > count || count > size)
                throw runtime_error("invalid dict header");
            auto entries = table + 32 + size * 4;
            for (unsigned i = 0; i < count && i < 256 && shown < length && shown < 12 && remaining; ++i) {
                auto p = entries + i * 24;
                auto v = word(p + 8);
                if (v == 1)
                    continue;
                --remaining;
                auto key = describe(word(p));
                append(key + ": " + describe(v));
            }
        } else if (length) {
            // slot_table.zig: slot zero is the table header. Zero and one
            // mark empty and deleted slots respectively.
            auto mask = field(value, "mask");
            for (unsigned i = 1; i <= mask && i <= 256 && shown < length && shown < 12 && remaining; ++i) {
                auto key = word(table + i * 16);
                if (key > 1) {
                    --remaining;
                    append(describe(key));
                }
            }
        }
    }
    --depth;
    if (shown < length)
        append("...");
    if (tuple && length == 1)
        out += ',';
    if (name == "B_set" && !length)
        return "set()";
    return out + (tuple ? ")" : list ? "]" : "}");
}

string Runtime::describe(addr_t addr) {
    if (!addr)
        return "None";
    auto name = className(addr);
    if (name.empty())
        return hex(addr);
    if (name == "B_str" || name == "B_bytes" || name == "B_bytearray")
        return stringValue(addr, name);
    if (name == "B_bigint")
        return bigint(object(addr, name));
    if (name == "B_list" || name == "B_tuple" || name == "B_dict" || name == "B_set")
        return collection(addr, name);
    if (name == "B_bool" || name == "B_float" || name == "B_int" || name == "B_u1"
        || name == "B_i8" || name == "B_i16" || name == "B_i32" || name == "B_u8"
        || name == "B_u16" || name == "B_u32" || name == "B_u64") {
        auto val = object(addr, name).GetChildMemberWithName("val");
        if (name == "B_float")
            return floating(word(val.GetLoadAddress()));
        auto n = number(val);
        if (name == "B_bool")
            return n ? "True" : "False";
        return starts(name, "B_u") ? to_string(n) : to_string(val.GetValueAsSigned());
    }
    if ((ends(name, "Error") || ends(name, "Exception")) && instanceOf(addr, "B_BaseException")) {
        auto msg = field(object(addr, "B_BaseException"), "error_message");
        if (msg && className(msg) == "B_str")
            return demangle(name) + "(" + stringValue(msg, "B_str") + ")";
    }
    return "<" + demangle(name) + " at " + hex(addr) + ">";
}

string Runtime::format(SBValue value) {
    depth = 0;
    remaining = 32;
    try {
        if (value.TypeIsPointerType())
            return describe(number(value));
        auto type = typeName(value);
        if (type == "bool")
            return number(value) ? "True" : "False";
        if (type == "int" || type == "i32" || type == "i16" || type == "i8") {
            SBError error;
            auto n = value.GetValueAsSigned(error);
            if (!error.Fail())
                return to_string(n);
        }
        if (type == "u64" || type == "u32" || type == "u16" || type == "u8")
            return to_string(number(value));
    } catch (const runtime_error &) {
        // Fall back to the original pointer when debug information or
        // part of an object is missing, for instance in a core file.
    }
    auto raw = text(value.GetValue());
    return raw.empty() ? "<unavailable>" : raw;
}

// Access the actual slot, so a boxed element keeps its dynamic class and
// an unboxed element is never interpreted as an address.
SBValue Runtime::element(addr_t addr, int64_t index) {
    auto name = className(addr);
    if (name != "B_list" && name != "B_tuple")
        throw runtime_error("only lists and tuples support indexing here");
    auto seq = sequence(object(addr, name), name == "B_tuple");
    if (index < 0)
        index += int64_t(seq.length);
    if (index < 0 || uint64_t(index) >= seq.length || uint64_t(index) > (UINT64_MAX - seq.data) / 8)
        throw runtime_error("index out of range");
    auto type = seq.kind == 0 ? target.GetBasicType(eBasicTypeVoid).GetPointerType()
              : target.GetBasicType(seq.kind == 1 ? eBasicTypeLongLong : eBasicTypeDouble);
    return target.CreateValueFromAddress("item", SBAddress(seq.data + uint64_t(index) * 8, target), type);
}

// Deactorizer stores an actor parameter as OWNERD_MODULED_NAMEG_capture.
static string fieldName(const string &raw) {
    auto separator = raw.rfind("D_");
    if (separator != string::npos) {
        for (const string suffix : {"G_capture", "G_native_capture"}) {
            if (ends(raw, suffix))
                return raw.substr(separator + 2, raw.size() - suffix.size() - separator - 2);
        }
    }
    return demangle(raw);
}

// Resolve only in-scope variables, fields and decimal subscripts. Never
// pass debugger input to an expression evaluator.
SBValue Runtime::lookup(SBFrame frame, const string &path) {
    auto end = path.find_first_of(".[");
    string name = path.substr(0, end);
    auto value = frame.FindVariable(name.c_str());
    if (!value.IsValid()) {
        auto vars = frame.GetVariables(true, true, false, true);
        for (unsigned i = 0; i < vars.GetSize(); ++i) {
            auto v = vars.GetValueAtIndex(i);
            if (demangle(text(v.GetName())) == name) {
                value = v;
                break;
            }
        }
    }
    // ZigSyntax.namesFor adds underscores to avoid shadowing imports.
    // An exact user spelling always wins, including "std_" itself.
    if (!value.IsValid() && (name == "std" || name == "rt" || name == "B" || name == "ext"))
        value = frame.FindVariable((name + "_").c_str());
    if (!value.IsValid())
        throw runtime_error("no variable named " + name + " in this frame");
    while (end != string::npos) {
        if (!value.TypeIsPointerType() || !number(value))
            throw runtime_error("expected a non-null object at " + path.substr(0, end));
        auto addr = number(value);
        auto start = end + 1;
        if (path[end] == '[') {
            int64_t index;
            auto last = path.data() + path.size();
            auto parsed = std::from_chars(path.data() + start, last, index);
            if (parsed.ec != std::errc{} || parsed.ptr == last || *parsed.ptr != ']')
                throw runtime_error("expected an integer index in brackets");
            value = element(addr, index);
            end = parsed.ptr + 1 - path.data();
            if (end == path.size())
                break;
            if (path[end] != '.' && path[end] != '[')
                throw runtime_error("expected a field or index after ']'");
        } else {
            end = path.find_first_of(".[", start);
            auto member = path.substr(start, end - start);
            auto cls = className(addr);
            if (cls.empty())
                throw runtime_error("not an Acton object");
            auto instance = object(addr, cls);
            value = instance.GetChildMemberWithName(member.c_str());
            if (!value.IsValid()) {
                for (unsigned i = 0; i < instance.GetNumChildren(); ++i) {
                    auto child = instance.GetChildAtIndex(i);
                    if (fieldName(text(child.GetName())) == member) {
                        value = child;
                        break;
                    }
                }
            }
            if (!value.IsValid())
                throw runtime_error("no field named " + member + " in " + demangle(cls));
        }
    }
    return value;
}

void Runtime::print(SBFrame frame, const string &path, SBCommandReturnObject &result) {
    auto value = lookup(frame, path);
    result.Printf("%s = %s\n", path.c_str(), format(value).c_str());
    if (!value.TypeIsPointerType() || !number(value))
        return;
    fields(number(value), result);
}

void Runtime::fields(addr_t addr, SBCommandReturnObject &result) {
    auto cls = className(addr);
    if (cls.find("Q_") == string::npos)
        return;
    auto instance = object(addr, cls);
    unsigned first = 1; // method table
    if (instanceOf(addr, "B_Actor"))
        first = object(addr, "B_Actor").GetNumChildren();
    for (unsigned i = first; i < instance.GetNumChildren() && i < first + 64; ++i) {
        auto v = instance.GetChildAtIndex(i);
        if (hidden(v))
            continue;
        auto name = text(v.GetName());
        if ((starts(name, "optional_") || starts(name, "$optional_")) && name.find("Q_") != string::npos) {
            result.Printf("  %s = %s (presence bits, raw fields below)\n", name.c_str(), hex(word(v.GetLoadAddress())).c_str());
            continue;
        }
        result.Printf("  %s: %s = %s\n", fieldName(name).c_str(), typeName(v).c_str(), format(v).c_str());
    }
    if (instance.GetNumChildren() > first + 64)
        result.AppendMessage("  ...");
}

static bool summary(SBValue value, SBTypeSummaryOptions, SBStream &stream) {
    try {
        if (!value.TypeIsPointerType())
            return false;
        Runtime rt(value.GetTarget());
        auto addr = number(value);
        if (!addr) {
            // A null Acton reference represents None. Leave unrelated Zig
            // pointers alone, including optionals in the runtime itself.
            auto type = text(value.GetTypeName());
            if (!starts(type, "?*__builtin__.h.") && !starts(type, "B_") && type != "$WORD")
                return false;
            stream.Print("None");
            return true;
        }
        if (rt.className(addr).empty())
            return false;
        auto s = rt.format(value);
        if (s == text(value.GetValue()))
            return false;
        stream.Print(s.c_str());
        return true;
    } catch (const std::exception &) {
        return false;
    }
}

void registerSummaries(SBDebugger debugger) {
    auto category = debugger.CreateCategory("ActonNative");
    SBTypeNameSpecifier names(R"(^(B_[a-zA-Z0-9_]+|[a-zA-Z_][a-zA-Z0-9_]*Q_[a-zA-Z0-9_]+|\$?WORD|\?\*[a-zA-Z_][a-zA-Z0-9_.]*)$)", true);
    auto callback = SBTypeSummary::CreateWithCallback(summary, eTypeOptionSkipPointers, "Acton value");
    category.AddTypeSummary(names, callback);
    category.SetEnabled(true);
}

} // namespace acton
