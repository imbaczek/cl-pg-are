/*
 * The pg-lisp standalone adapter supplies the C locale, allocator and error
 * handling. Include it here to reuse its private per-call state. Its public
 * substring entry point only returns one pair and conflates an absent first
 * group with a failed match.
 */
#include "regex-support.c"

static int
compare_spans(RegexCall *call, const pg_wchar *pattern, size_t plen,
              const pg_wchar *text, size_t tlen, int flags,
              int64_t *spans, size_t capacity, char *error, size_t error_size)
{
    regex_t re;
    int status;
    size_t count;
    regmatch_t *matches;

    if (setjmp(call->unwind))
        return -2;

    status = pg_regcomp(&re, pattern, plen, flags, C_COLLATION_OID);
    if (status != REG_OKAY)
    {
        if (status == REG_ESPACE || status == REG_ETOOBIG ||
            status == REG_ECOLORS || status == REG_ASSERT ||
            status == REG_INVARG || status == REG_MIXED)
            return -2;
        pg_regerror(status, NULL, error, error_size);
        return -1;
    }

    /* Never compare a truncated capture vector. */
    count = re.re_nsub + 1;
    if (count > capacity)
    {
        pg_regfree(&re);
        return -2;
    }
    matches = palloc_mul_extended(sizeof(*matches), count, 0);
    if (!matches)
    {
        pg_regfree(&re);
        return -2;
    }
    status = pg_regexec(&re, text, tlen, 0, NULL, count, matches, 0);
    if (status == REG_OKAY)
        for (size_t i = 0; i < count; ++i)
        {
            spans[2*i] = matches[i].rm_so;
            spans[2*i+1] = matches[i].rm_eo;
        }
    pg_regfree(&re);
    return status == REG_OKAY ? (int) count : status == REG_NOMATCH ? 0 : -2;
}

/* Return pair count including group zero, 0 for miss, -1 for syntax errors,
 * -2 for execution limits or an unavailable result. Offsets are half-open. */
__attribute__((visibility("default"))) int
pg_are_reference(const pg_wchar *pattern, size_t plen,
                 const pg_wchar *text, size_t tlen, int ignore_case,
                 int64_t *spans, size_t capacity, char *error, size_t error_size)
{
    RegexCall call = {0};
    int result;

    if (active_call || lock_regex(NULL) != REG_OKAY)
        return -2;
    call.stack_base = (uintptr_t) &call;
    active_call = &call;
    result = compare_spans(&call, pattern, plen, text, tlen,
                           REG_ADVANCED | (ignore_case ? REG_ICASE : 0),
                           spans, capacity, error, error_size);
    while (call.allocations)
        pfree(call.allocations + 1);
    active_call = NULL;
    pthread_mutex_unlock(&regex_lock);
    return result;
}
