#include "acton.h"

#include <charconv>
#include <set>

namespace acton {

using std::runtime_error;
using std::to_string;

// The worker index is in the thread name (main_loop in rts.c). An actor
// may run on different workers between stops. Never infer it from affinity.
static SBValue contexts(SBTarget target) {
    auto values = target.FindFirstGlobalVariable("wctxs");
    if (!values.IsValid() || !values.GetType().IsArrayType())
        throw runtime_error("no worker debug information (wctxs)");
    return values;
}

// Only the extra workers get a pthread name. Worker zero runs the
// event loop from the RTS main function itself.
static string workerName(SBThread thread) {
    auto name = text(thread.GetName());
    if (starts(name, "Worker "))
        return name;
    for (unsigned i = 0; i < thread.GetNumFrames(); ++i) {
        auto frame = thread.GetFrameAtIndex(i);
        if (text(frame.GetFunctionName()) == "main" &&
            text(frame.GetLineEntry().GetFileSpec().GetFilename()) == "rts.c")
            return "Worker 0";
    }
    return {};
}

static addr_t runningActor(SBTarget target, SBValue ctx, unsigned i) {
    if (!i) {
        auto self = target.FindFirstGlobalVariable("self_actor");
        if (self.IsValid())
            return number(self);
    }
    return field(ctx, "actor");
}

string Runtime::actorName(addr_t addr) {
    if (!addr)
        return "none";
    auto name = className(addr);
    if (name.empty())
        throw runtime_error(hex(addr) + " is not an Acton object");
    auto id = int64_t(field(object(addr, "B_Actor"), "$globkey"));
    return demangle(name) + " #" + to_string(id) + " at " + hex(addr);
}

void Runtime::workers(SBCommandReturnObject &result) {
    auto values = contexts(target);
    auto selected = workerName(process.GetSelectedThread());
    for (unsigned i = 0; i < values.GetNumChildren(); ++i) {
        auto ctx = values.GetChildAtIndex(i);
        if (!number(ctx))
            continue;
        auto addr = runningActor(target, ctx, i);
        string worker = "Worker " + to_string(i);
        result.Printf("%s%s  %s\n", worker == selected ? "* " : "  ", worker.c_str(),
                      addr ? actorName(addr).c_str() : "idle");
    }
}

// MARK_RESULT and MARK_EXCEPTION in rts.c are sentinels, never pointers.
string Runtime::message(addr_t addr) {
    if (className(addr) != "B_Msg")
        throw runtime_error("invalid message at " + hex(addr));
    auto msg = object(addr, "B_Msg");
    auto cont = field(msg, "$cont");
    string s = hex(addr) + " to " + actorName(field(msg, "$to"));
    if (cont <= 1)
        s += cont ? " (exception)" : " (completed)";
    else
        s += " via " + describe(cont);
    auto waiting = field(msg, "$waiting");
    if (waiting)
        s += ", waiter " + actorName(waiting);
    return s;
}

void Runtime::actor(SBFrame frame, const Args &args, SBCommandReturnObject &result) {
    if (args.size() > 1)
        throw runtime_error("usage: acton actor [NAME|ADDRESS|--root]");
    addr_t addr = 0;
    if (args.empty()) {
        auto values = contexts(target);
        auto thread = workerName(frame.GetThread());
        for (unsigned i = 0; i < values.GetNumChildren(); ++i) {
            if (thread == "Worker " + to_string(i)) {
                addr = runningActor(target, values.GetChildAtIndex(i), i);
                break;
            }
        }
        if (!addr)
            throw runtime_error("no actor on this thread. Try acton workers or acton actor self");
    } else if (args[0] == "--root") {
        addr = number(target.FindFirstGlobalVariable("root_actor"));
    } else if (starts(args[0], "0x")) {
        auto end = args[0].data() + args[0].size();
        auto parsed = std::from_chars(args[0].data() + 2, end, addr, 16);
        if (parsed.ec != std::errc{} || parsed.ptr != end)
            throw runtime_error("invalid actor address");
    } else {
        auto value = lookup(frame, args[0]);
        if (!value.TypeIsPointerType())
            throw runtime_error("expected an actor reference");
        addr = number(value);
    }

    if (!addr || !instanceOf(addr, "B_Actor"))
        throw runtime_error(hex(addr) + " is not an actor");

    auto actor = object(addr, "B_Actor");
    result.AppendMessage(actorName(addr).c_str());
    // A native backtrace ends at the scheduler. Follow the actual messages
    // that suspend actors, without inventing stack frames for prior calls.
    std::set<addr_t> waiting{addr};
    auto wait = field(actor, "$waitsfor");
    while (wait) {
        result.Printf("  waiting for %s\n", message(wait).c_str());
        auto msg = object(wait, "B_Msg");
        auto recipient = field(msg, "$to");
        if (!recipient || field(msg, "$cont") <= 1)
            break;
        if (!waiting.insert(recipient).second) {
            result.Printf("  wait cycle at %s\n", hex(recipient).c_str());
            break;
        }
        if (waiting.size() > 16) {
            result.AppendMessage("  ...");
            break;
        }
        wait = field(object(recipient, "B_Actor"), "$waitsfor");
    }

    auto queue = [&](const char *label, addr_t m) {
        std::set<addr_t> seen;
        if (!m)
            result.Printf("  %s empty\n", label);
        while (m) {
            if (!seen.insert(m).second) {
                result.Printf("  %s cycle at %s\n", label, hex(m).c_str());
                break;
            }
            if (seen.size() > 16) {
                result.Printf("  %s ...\n", label);
                break;
            }
            result.Printf("  %s %s\n", label, message(m).c_str());
            m = field(object(m, "B_Msg"), "$next");
        }
    };
    queue("mailbox", field(actor, "B_Msg"));
    queue("outgoing", field(actor, "$outgoing"));
    fields(addr, result);
}

} // namespace acton
