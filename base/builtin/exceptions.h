#include <setjmp.h>

// setjmp/longjmp for try/raise. On macOS and the BSDs, plain setjmp/longjmp
// also save and restore the signal mask, which costs a sigprocmask system
// call on every try entry and every raise (~10x slower exception handling).
// Nothing raises out of a signal handler, so the mask never needs restoring
// and _setjmp/_longjmp, which skip it, are safe. glibc and musl setjmp do not
// save the mask and Windows has none, so use plain setjmp/longjmp there.
#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__NetBSD__) || defined(__OpenBSD__) || defined(__DragonFly__)
#define $SETJMP(buf)        _setjmp(buf)
#define $LONGJMP(buf, val)  _longjmp(buf, val)
#else
#define $SETJMP(buf)        setjmp(buf)
#define $LONGJMP(buf, val)  longjmp(buf, val)
#endif

// An exception frame. $PUSH(frame) links a frame that the caller owns, so
// pushing allocates nothing. A try keeps its frame in a local variable of the
// function that runs it, and that function pops the frame with $DROP or $POP
// before it returns, as setjmp requires. Each active try therefore takes
// sizeof(struct JumpBuf) of C stack: 208 bytes on macOS arm64, 216 on x86_64
// Linux and 328 on aarch64 Linux. $RAISE writes the exception in flight
// (xval) and $POP reads it only through jump_top, never through the local
// variable, which keeps it valid after the longjmp without volatile. The GC
// finds it when it scans the thread's stack. The one frame that outlives the
// function that pushed it is the worker loop's (see jump0 in WorkerCtx).
struct JumpBuf;
typedef struct JumpBuf *JumpBuf;
struct JumpBuf {
    jmp_buf buf;
    B_BaseException xval;
    JumpBuf prev;
};

_Noreturn B_value $RAISE(B_BaseException e);
// Raises IndexError for the index ix with the message msg. Out of line and
// cold: a function that checks an index stays small enough to inline into
// its callers only without the allocation of the exception, its __init__
// and the store of its Show witness.
__attribute__((noinline, cold))
_Noreturn void B_IndexError_raise(int64_t ix, B_str msg);
// Raises KeyError for key, which show_key shows, with the message msg
__attribute__((noinline, cold))
_Noreturn void B_KeyError_raise(B_Show show_key, $WORD key, B_str msg);
B_BaseException $exceptionShow(B_Show, B_BaseException);
B_str B_exception_str(B_BaseException);
B_str B_exception_repr(B_BaseException);
extern struct B_ShowD_BaseException B_ShowD_BaseExceptionG_instance;
JumpBuf $PUSH_BUF(JumpBuf frame);
void $DROP();
B_BaseException $POP();
#define $PUSH(frame)        (!$SETJMP($PUSH_BUF(frame)->buf))
#define $PUSHF $PUSH

// File-scope initializer for an exception with a fixed ASCII string literal.
// The exception and its string have static storage; raising only updates the catch
// frame, so they can be shared by all workers. Any other fields must also have
// fixed values; omitted pointer fields are None. Keep per-call payloads in
// separately constructed exceptions.
#define STATIC_EXCEPTION($T, msg) { \
    .$class = &$T ## G_methods, \
    ._exception_show = (B_value)&B_ShowD_BaseExceptionG_instance, \
    .error_message = &(struct B_str){ \
        &B_strG_methods, sizeof("" msg) - 1, sizeof("" msg) - 1, (unsigned char *)("" msg) \
    } \
}

 
/*
  Exceptions hierarchy in Python 3.8 according to

  https://docs.python.org/3/library/exceptions.html

  BaseException
  +-- SystemExit
  +-- KeyboardInterrupt
  +-- GeneratorExit
  +-- Exception
  +-- StopIteration
  +-- StopAsyncIteration
  +-- ArithmeticError
  |    +-- FloatingPointError              ***
  |    +-- OverflowError
  |    +-- ZeroDivisionError
  +-- AssertionError
  +-- AttributeError
  +-- BufferError                          ***
  +-- EOFError
  +-- ImportError                          ***
  |    +-- ModuleNotFoundError             ***
  +-- LookupError           
  |    +-- IndexError
  |    +-- KeyError
  +-- MemoryError
  +-- NameError                            ***
  |    +-- UnboundLocalError               ***
  +-- OSError
  |    +-- BlockingIOError
  |    +-- ChildProcessError
  |    +-- ConnectionError
  |    |    +-- BrokenPipeError
  |    |    +-- ConnectionAbortedError
  |    |    +-- ConnectionRefusedError
  |    |    +-- ConnectionResetError
  |    +-- FileExistsError
  |    +-- FileNotFoundError
  |    +-- InterruptedError
  |    +-- IsADirectoryError
  |    +-- NotADirectoryError
  |    +-- PermissionError
  |    +-- ProcessLookupError
  |    +-- TimeoutError
  +-- ReferenceError                       ***
  +-- RuntimeError
  |    +-- NotImplementedError
  |    +-- RecursionError
  +-- SyntaxError                          ***
  |    +-- IndentationError
  |         +-- TabError
  +-- SystemError
  +-- TypeError                            ***
  +-- ValueError
  |    +-- UnicodeError
  |         +-- UnicodeDecodeError
  |         +-- UnicodeEncodeError
  |         +-- UnicodeTranslateError
  +-- Warning
  +-- DeprecationWarning
  +-- PendingDeprecationWarning
  +-- RuntimeWarning
  +-- SyntaxWarning
  +-- UserWarning
  +-- FutureWarning
  +-- ImportWarning
  +-- UnicodeWarning
  +-- BytesWarning
  +-- ResourceWarning

  Plus the (hidden) primitive exceptions that implement control flow in the presence of finalizers:

  +-- $SEQ
  +-- $BRK
  +-- $CNT
  +-- $RET
 
*/

// The hidden exceptions, their classes and the other functions declared
// below are in exceptions.zig. Their class structs hold the descriptors of
// their objects from the start.

struct $SEQ;
struct $BRK;
struct $CNT;
struct $RET;

typedef struct $SEQ *$SEQ;
typedef struct $BRK *$BRK;
typedef struct $CNT *$CNT;
typedef struct $RET *$RET;

struct $SEQG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) ($SEQ);
    void (*__serialize__) ($SEQ, $Serial$state);
    $SEQ (*__deserialize__) ($SEQ, $Serial$state);
};
struct $SEQ {
    struct $SEQG_class *$class;
    B_str error_message;
    _Atomic(B_value) _exception_show;
};
struct $BRKG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) ($BRK);
    void (*__serialize__) ($BRK, $Serial$state);
    $BRK (*__deserialize__) ($BRK, $Serial$state);
};
struct $BRK {
    struct $BRKG_class *$class;
    B_str error_message;
    _Atomic(B_value) _exception_show;
};
struct $CNTG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) ($CNT);
    void (*__serialize__) ($CNT, $Serial$state);
    $CNT (*__deserialize__) ($CNT, $Serial$state);
};
struct $CNT {
    struct $CNTG_class *$class;
    B_str error_message;
    _Atomic(B_value) _exception_show;
};
struct $RETG_class {
    char *$name;
    GC_word $GCdescr;
    int $class_id;
    $SuperG_class $superclass;
    B_NoneType (*__init__) ($RET, B_value);
    void (*__serialize__) ($RET, $Serial$state);
    $RET (*__deserialize__) ($RET, $Serial$state);
};
struct $RET {
    struct $RETG_class *$class;
    B_str error_message;
    _Atomic(B_value) _exception_show;
    B_value val;
};

extern struct $SEQG_class $SEQG_methods;
extern struct $BRKG_class $BRKG_methods;
extern struct $CNTG_class $CNTG_methods;
extern struct $RETG_class $RETG_methods;

// The only exceptions of $SEQ, $BRK and $CNT, and a new $RET with its value
$SEQ $SEQG_new(void);
$BRK $BRKG_new(void);
$CNT $CNTG_new(void);
$RET $RETG_new(B_value);

// Raises ValueError with the message str, for x! when x is None
$WORD $raiseValueError(B_str str);

// Generated for the class BaseException in __builtin__.act
void B_BaseExceptionD___serialize__(B_BaseException, $Serial$state);
B_BaseException B_BaseExceptionD___deserialize__(B_BaseException, $Serial$state);

// Witness-free native exception formatters.
B_str B_BaseException_str(B_BaseException self);
B_str B_BaseException_repr(B_BaseException self);
B_str B_IndexError_str(B_IndexError self);
B_str B_IndexError_repr(B_IndexError self);
B_str B_KeyError_str(B_KeyError self);
B_str B_KeyError_repr(B_KeyError self);
B_str B_FileNotFoundError_str(B_FileNotFoundError self);
B_str B_FileNotFoundError_repr(B_FileNotFoundError self);
