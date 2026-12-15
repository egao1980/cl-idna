/* gen-icu.c: ICU4C UTS #46 reference for cl-idna tests.
 *
 * Reads lines of hex code points ("62 FC 63 68 65 72 2E 64 65") on stdin and
 * prints one Lisp form per line:
 *   ((input cps) (nameToASCII cps) ascii-error-p (nameToUnicode cps) unicode-error-p)
 * Options: nontransitional, STD3 rules, CheckBidi, CheckJoiners (ICU always
 * checks hyphens and DNS lengths in ToASCII).
 *
 * Build and run (Homebrew ICU 79 = Unicode 18):
 *   ICU=$(brew --prefix icu4c@79)
 *   cc -o /tmp/gen-icu tests/fixtures/gen-icu.c -I$ICU/include -L$ICU/lib -licuuc
 *   perl -CSD -ne 'chomp; print join(" ", map {sprintf "%X", ord} split //), "\n"' \
 *     tests/fixtures/icu-hosts.txt | /tmp/gen-icu > tests/fixtures/icu-hosts.sexp
 */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unicode/uidna.h>
#include <unicode/uversion.h>
#include <unicode/uchar.h>

#define CAP 4096

static int to_utf16(const unsigned long *cps, int n, UChar *out) {
    int len = 0;
    for (int i = 0; i < n; i++) {
        unsigned long c = cps[i];
        if (c > 0xFFFF) {
            c -= 0x10000;
            out[len++] = (UChar)(0xD800 + (c >> 10));
            out[len++] = (UChar)(0xDC00 + (c & 0x3FF));
        } else {
            out[len++] = (UChar)c;
        }
    }
    return len;
}

static void print_cps(const UChar *s, int len) {
    printf("(");
    for (int i = 0; i < len; i++) {
        unsigned long c = s[i];
        if (c >= 0xD800 && c <= 0xDBFF && i + 1 < len && s[i + 1] >= 0xDC00 && s[i + 1] <= 0xDFFF) {
            c = 0x10000 + ((c - 0xD800) << 10) + (s[i + 1] - 0xDC00);
            i++;
        }
        printf(i ? " #x%lX" : "#x%lX", c);
    }
    printf(")");
}

int main(void) {
    UErrorCode status = U_ZERO_ERROR;
    UIDNA *idna = uidna_openUTS46(UIDNA_USE_STD3_RULES | UIDNA_CHECK_BIDI | UIDNA_CHECK_CONTEXTJ |
                                  UIDNA_NONTRANSITIONAL_TO_ASCII | UIDNA_NONTRANSITIONAL_TO_UNICODE,
                                  &status);
    if (U_FAILURE(status)) { fprintf(stderr, "uidna_openUTS46: %s\n", u_errorName(status)); return 1; }
    UVersionInfo v; char vs[U_MAX_VERSION_STRING_LENGTH];
    u_getUnicodeVersion(v); u_versionToString(v, vs);
    printf(";; ICU4C %s, Unicode %s\n", U_ICU_VERSION, vs);
    char line[CAP];
    while (fgets(line, sizeof line, stdin)) {
        unsigned long cps[CAP]; int n = 0;
        for (char *p = strtok(line, " \t\r\n"); p; p = strtok(NULL, " \t\r\n"))
            cps[n++] = strtoul(p, NULL, 16);
        UChar src[CAP], dst[CAP];
        int srclen = to_utf16(cps, n, src);
        printf("(");
        print_cps(src, srclen);
        UIDNAInfo info = UIDNA_INFO_INITIALIZER;
        status = U_ZERO_ERROR;
        int len = uidna_nameToASCII(idna, src, srclen, dst, CAP, &info, &status);
        printf(" "); print_cps(dst, U_SUCCESS(status) ? len : 0);
        printf(" %s", (U_FAILURE(status) || info.errors) ? "t" : "nil");
        UIDNAInfo info2 = UIDNA_INFO_INITIALIZER;
        status = U_ZERO_ERROR;
        len = uidna_nameToUnicode(idna, src, srclen, dst, CAP, &info2, &status);
        printf(" "); print_cps(dst, U_SUCCESS(status) ? len : 0);
        printf(" %s)\n", (U_FAILURE(status) || info2.errors) ? "t" : "nil");
    }
    uidna_close(idna);
    return 0;
}
