# Wrapping C libraries in Acton

C can implement individual functions and methods of a module. The module declares them in Acton, with their types and the body `NotImplemented`, and the C code is in a file next to it: `foo.ext.c` for `foo.act`. The chapter [Integrating C libraries](acton-guide/src/ext/integrating_c_library.md) of the Acton guide goes through an example, from the declaration to the C code and the build of the library.

## Considerations

- The Acton RTS runs multiple concurrent threads that run actors and as such it is of utmost importance that the C libraries used are thread safe.

- All functions in Acton are run synchronously. Never ever ever perform I/O (which might never complete) or other similar operations, instead, model your C thing as an actor. Actor methods calls are always asynchronous and thus might never return. By design, there is no way to do blocking I/O in Acton, however, since you are writing things in C, there's enough rope to hang yourself (and your Acton system)...

- Actors can be resumed if they die or are migrated from another compute node. If you keep state, make sure it survives a resumption (and implicitly the snapshotting of its state). There is a `__resume__` callback that can be used as a hook point to perform extra steps after an actor has been deserialized into memory.
