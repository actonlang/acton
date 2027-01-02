// This adapter is built into liblldb. The commands and formatters are also
// usable as a standalone SB API plugin in a stock debugger.
#include "lldb/API/SBDebugger.h"
#include "lldb/Core/Debugger.h"
#include "lldb/Core/PluginManager.h"
#include "lldb/Target/Language.h"

namespace lldb {
bool PluginInitialize(SBDebugger debugger);
}

namespace {

class ActonLanguage final : public lldb_private::Language {
public:
    static void Initialize() {
        lldb_private::PluginManager::RegisterPlugin(
            "acton", "Acton language", create, initializeDebugger);
    }

    static void Terminate() {
        lldb_private::PluginManager::UnregisterPlugin(create);
    }

    llvm::StringRef GetPluginName() override { return "acton"; }
    lldb::LanguageType GetLanguageType() const override { return lldb::eLanguageTypeActon; }
    bool IsSourceFile(llvm::StringRef path) const override { return path.ends_with(".act"); }
    llvm::StringRef GetInstanceName() override { return "self"; }
    llvm::StringRef GetNilReferenceSummaryString() override { return "None"; }

private:
    static Language *create(lldb::LanguageType language) {
        return language == lldb::eLanguageTypeActon ? new ActonLanguage() : nullptr;
    }

    static void initializeDebugger(lldb_private::Debugger &debugger) {
        lldb::PluginInitialize(lldb::SBDebugger::FindDebuggerWithID(debugger.GetID()));
    }
};

} // namespace

LLDB_PLUGIN_DEFINE(ActonLanguage)
