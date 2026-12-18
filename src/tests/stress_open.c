/*
 * Corrupted-file stress test for cg_open.
 *
 * For every data-carrying node in each input file, apply one corruption at
 * a time to a scratch copy and cg_open it in a forked child. A child that
 * dies (sanitizer abort, signal, or 20 s timeout) is reported as a failure.
 * cg_open returning an error is the expected outcome and is not a failure.
 *
 * Corruptions: change the data type to U4, empty the node (MT), shrink every
 * dimension to 1, grow the first dimension, force rank 3.
 *
 * usage: stress_open <workdir> <file.cgns>...
 * Input files that do not exist are skipped. Exits 1 if any child crashed.
 *
 * POSIX only (fork). Built when CGNS_ENABLE_STRESS_TESTS is ON; run weekly
 * in CI under ASan (.github/workflows/stress.yml).
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <signal.h>
#include <sys/wait.h>

#include "cgnslib.h"
#include "cgns_io.h"

#define MAXNODES 20000
#define MAXPATH 512

static char paths[MAXNODES][MAXPATH];
static int npaths;

static const char *MUT[] = {"u4", "mt", "shrink", "grow", "rank3"};
#define NMUT (int)(sizeof(MUT) / sizeof(MUT[0]))

static int copy_file(const char *src, const char *dst)
{
    char b[65536];
    size_t n;
    FILE *i = fopen(src, "rb"), *o;

    if (!i) return 1;
    if (!(o = fopen(dst, "wb"))) {
        fclose(i);
        return 1;
    }
    while ((n = fread(b, 1, sizeof b, i)) > 0) {
        if (fwrite(b, 1, n, o) != n) {
            fclose(i);
            fclose(o);
            return 1;
        }
    }
    fclose(i);
    return fclose(o) != 0;
}

static void walk(int cgio, double id, const char *path)
{
    int nc, i, len;
    char name[CGIO_MAX_NAME_LENGTH + 1], type[CGIO_MAX_DATATYPE_LENGTH + 1];
    char child[1024];
    double *ids;

    if (path[0] && npaths < MAXNODES && cgio_get_data_type(cgio, id, type) == 0 &&
        strcmp(type, "MT") && strcmp(type, "LK"))
        snprintf(paths[npaths++], MAXPATH, "%s", path);
    if (cgio_number_children(cgio, id, &nc) || nc <= 0) return;
    if (!(ids = malloc(nc * sizeof(double)))) return;
    if (cgio_children_ids(cgio, id, 1, nc, &len, ids) == 0) {
        for (i = 0; i < len; i++) {
            if (cgio_get_name(cgio, ids[i], name)) continue;
            snprintf(child, sizeof(child), "%s/%s", path, name);
            walk(cgio, ids[i], child);
        }
    }
    free(ids);
}

/* Apply corruption m to node path in fname. Returns 0 if applied. */
static int mutate(const char *fname, const char *path, int m)
{
    int cgio, ndim, n, ier;
    double root, id;
    char type[CGIO_MAX_DATATYPE_LENGTH + 1];
    cgsize_t dims[CGIO_MAX_DIMENSIONS], nd[CGIO_MAX_DIMENSIONS], cnt = 1, k;
    char *buf;

    if (cgio_open_file(fname, CGIO_MODE_MODIFY, CGIO_FILE_NONE, &cgio)) return 1;
    if (cgio_get_root_id(cgio, &root) || cgio_get_node_id(cgio, root, path, &id) ||
        cgio_get_data_type(cgio, id, type) ||
        cgio_get_dimensions(cgio, id, &ndim, dims) || ndim < 1) {
        cgio_close_file(cgio);
        return 1;
    }
    for (n = 0; n < ndim; n++) nd[n] = dims[n];
    switch (m) {
    case 0: strcpy(type, "U4"); break;
    case 1:
        ier = cgio_set_dimensions(cgio, id, "MT", 0, NULL);
        cgio_close_file(cgio);
        return ier;
    case 2: for (n = 0; n < ndim; n++) nd[n] = 1; break;
    case 3: nd[0] = dims[0] + 3; break;
    case 4: ndim = 3; nd[0] = nd[1] = nd[2] = 2; break;
    }
    for (n = 0; n < ndim; n++) cnt *= nd[n];
    if (cnt < 1 || cnt > 1000000) {
        cgio_close_file(cgio);
        return 1;
    }
    /* 16 bytes per value covers every CGNS data type */
    if (!(buf = malloc((size_t)cnt * 16))) {
        cgio_close_file(cgio);
        return 1;
    }
    for (k = 0; k < cnt * 16; k++) buf[k] = (char)(k * 7 + 1);
    ier = cgio_set_dimensions(cgio, id, type, ndim, nd) ||
          cgio_write_all_data(cgio, id, buf);
    free(buf);
    cgio_close_file(cgio);
    return ier;
}

static int stress_file(const char *src, const char *workdir, int *runs)
{
    int cgio, p, m, fn, status, crashes = 0;
    double root;
    char work[1024];
    pid_t pid;

    npaths = 0;
    if (cgio_open_file(src, CGIO_MODE_READ, CGIO_FILE_NONE, &cgio)) {
        printf("SKIP %s (cannot open)\n", src);
        return 0;
    }
    cgio_get_root_id(cgio, &root);
    walk(cgio, root, "");
    cgio_close_file(cgio);

    snprintf(work, sizeof(work), "%s/stress_open_work.cgns", workdir);
    for (p = 0; p < npaths; p++) {
        for (m = 0; m < NMUT; m++) {
            if (copy_file(src, work)) {
                fprintf(stderr, "cannot write %s\n", work);
                exit(2);
            }
            if (mutate(work, paths[p], m)) continue;
            (*runs)++;
            fflush(stdout);
            pid = fork();
            if (pid < 0) {
                perror("fork");
                exit(2);
            }
            if (pid == 0) {
                if (!freopen("/dev/null", "w", stderr)) _exit(3);
                alarm(20);
                if (cg_open(work, CG_MODE_READ, &fn) == CG_OK) cg_close(fn);
                _exit(0);
            }
            waitpid(pid, &status, 0);
            if (!(WIFEXITED(status) && WEXITSTATUS(status) == 0)) {
                crashes++;
                printf("CRASH %s %s [%s]%s\n", src, paths[p], MUT[m],
                       WIFSIGNALED(status) && WTERMSIG(status) == SIGALRM
                           ? " HANG" : "");
            }
        }
    }
    printf("%s: nodes=%d crashes=%d\n", src, npaths, crashes);
    return crashes;
}

int main(int argc, char *argv[])
{
    int i, runs = 0, crashes = 0;

    if (argc < 3) {
        fprintf(stderr, "usage: %s <workdir> <file.cgns>...\n", argv[0]);
        return 2;
    }
    for (i = 2; i < argc; i++) {
        if (access(argv[i], R_OK)) {
            printf("SKIP %s (missing)\n", argv[i]);
            continue;
        }
        crashes += stress_file(argv[i], argv[1], &runs);
    }
    printf("SUMMARY runs=%d crashes=%d\n", runs, crashes);
    if (runs == 0) {
        fprintf(stderr, "no mutations were run; were the input files built?\n");
        return 1;
    }
    return crashes ? 1 : 0;
}
