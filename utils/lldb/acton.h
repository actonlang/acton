// The public LLDB API is the entire interface to the host debugger.
#pragma once

#include <lldb/API/SBCommandInterpreter.h>
#include <lldb/API/SBCommandReturnObject.h>
#include <lldb/API/SBFrame.h>
#include <lldb/API/SBProcess.h>
#include <lldb/API/SBThread.h>

#include <stdexcept>
#include <string>
#include <vector>

namespace acton {

using namespace lldb;
using std::string;
using Args = std::vector<string>;

inline string text(const char *s) { return s ? s : ""; }

inline bool starts(const string &s, const string &prefix) {
    return s.compare(0, prefix.size(), prefix) == 0;
}

inline bool ends(const string &s, const string &suffix) {
    return s.size() >= suffix.size() && s.compare(s.size() - suffix.size(), suffix.size(), suffix) == 0;
}

string hex(addr_t addr);
string demangle(string name);
void trimUTF8(string &s, size_t limit);
string typeName(SBValue value);
bool hidden(SBValue value);
uint64_t number(SBValue value);
uint64_t field(SBValue value, const char *name);
void registerSummaries(SBDebugger debugger);

// All memory and type lookups belong to this stop and this target. Nothing
// here evaluates expressions in the program, even when expanding a value.
struct Runtime {
    SBTarget target;
    SBProcess process;

    explicit Runtime(SBTarget target);
    string format(SBValue value);
    string className(addr_t addr);
    void print(SBFrame frame, const string &path, SBCommandReturnObject &result);

    void workers(SBCommandReturnObject &result);
    void actor(SBFrame frame, const Args &args, SBCommandReturnObject &result);

private:
    void read(addr_t addr, void *data, size_t size);
    uint64_t word(addr_t addr);
    SBValue object(addr_t addr, const string &name);
    string describe(addr_t addr);
    SBValue lookup(SBFrame frame, const string &path);
    string tableName(addr_t table);
    bool instanceOf(addr_t addr, const string &base);
    string stringValue(addr_t addr, const string &name);
    string bigint(SBValue value);
    string collection(addr_t addr, const string &name);
    SBValue element(addr_t addr, int64_t index);
    void fields(addr_t addr, SBCommandReturnObject &result);
    string actorName(addr_t addr);
    string message(addr_t addr);
    unsigned depth = 0;
    unsigned remaining = 0;
};

} // namespace acton
