/* The start of a program nova-nix runs that is not a builder: the sandbox
 * helper, and each program the evaluator runs (Nix.Process).  It starts
 * as the process library's fork and exec start one, with every descriptor
 * past the standard ones closed as upstream's child closes them
 * (nn_descriptors.h) rather than by every number below the limit on open
 * files.  POSIX only, since Windows starts a program through the process
 * library, where the file compiles to this declaration alone. */
#ifndef NN_PROCESS_H
#define NN_PROCESS_H

/* What a standard stream of the program is given in place of a
 * descriptor: none, so the stream is closed, and this process's own, so
 * the stream is left as it is, closing at the exec where it is marked to. */
#define NN_PROCESS_STREAM_CLOSED (-1)
#define NN_PROCESS_STREAM_KEPT (-2)

/* Start PROGRAM with the arguments ARGV, NULL-terminated, the first of
 * them the name it runs under, and the environment ENVP, NULL-terminated,
 * or this process's own for a NULL ENVP; in the directory CWD, or this
 * process's for a NULL CWD; with INPUT_FD, OUTPUT_FD and ERROR_FD as its
 * standard input, output and error, each a descriptor, open across the
 * exec, or NN_PROCESS_STREAM_CLOSED or NN_PROCESS_STREAM_KEPT; with the
 * signal mask of the calling thread and every signal this process catches
 * at its default; and with every other descriptor closed.  A PROGRAM with
 * no slash is looked for in the directories of SEARCH, separated by
 * colons, or of the path the system's own search takes where PATH is
 * unset for a NULL SEARCH, as glibc's execvpe looks on Linux and
 * posix_spawnp on macOS, and one the system cannot execute is run as a
 * script of /bin/sh's, as those run one.  Answers 0 with the child's
 * process id in *PID once the program has replaced the child, or the
 * errno of the step that failed, with the call that failed named in
 * *FAILED as the process library's fork names it and no child left
 * behind. */
int nn_process_start(const char *program, char *const argv[], char *const envp[], const char *cwd,
                     const char *search, int input_fd, int output_fd, int error_fd, int *pid, const char **failed);

#endif
