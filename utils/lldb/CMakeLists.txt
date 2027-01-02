# Included from the pinned LLDB source tree as a built-in language plugin.
add_lldb_library(lldbPluginActonLanguage PLUGIN
  ActonLanguage.cpp
  plugin.cpp
  actors.cpp
  values.cpp

  DEPENDS
    lldb-sbapi-dwarf-enums
  LINK_LIBS
    lldbCore
    lldbTarget
)

# The command handlers catch their own exceptions at the SB API boundary.
set_source_files_properties(plugin.cpp actors.cpp values.cpp PROPERTIES
  COMPILE_OPTIONS "-fexceptions"
  SKIP_PRECOMPILE_HEADERS ON
)
