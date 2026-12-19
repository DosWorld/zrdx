/*
 * CRT386: startup code of the dual tools (zbind, zconf,
 * aligner) for a 386. The MinGW startup code has LOCK CMPXCHG
 * (a 486 instruction). This entry point only prepares the
 * MSVCRT, calls main() and leaves through exit(), which flushes
 * the streams. Link with -nostartfiles -Wl,-e,_start386.
 */
extern int __cdecl main(int, char **, char **);
extern int __cdecl __getmainargs(int *, char ***, char ***,
                                 int, int *);
extern void __cdecl __set_app_type(int);
extern void __cdecl _fpreset(void);
extern void __cdecl exit(int);

/* the process entry: Windows gives no 16-byte stack alignment */
void __cdecl __attribute__((force_align_arg_pointer))
start386(void)
{
    int argc;
    int info = 0;               /* _startupinfo: newmode = 0 */
    char **argv;
    char **envp;

    __set_app_type(1);          /* _CONSOLE_APP */
    _fpreset();
    if (__getmainargs(&argc, &argv, &envp, 0, &info) != 0)
        exit(255);
    exit(main(argc, argv, envp));
}

/* gcc calls __main from main() for the C++ constructors */
void __cdecl __main(void)
{
}
