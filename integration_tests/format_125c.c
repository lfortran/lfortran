#include <locale.h>
#include <stddef.h>

/* Try to switch LC_NUMERIC to a locale whose decimal separator is ','.
 * Returns 1 if a comma-decimal numeric locale is now active, 0 otherwise. */
int format_125_set_comma_locale(void) {
    static const char *const candidates[] = {
        "de_DE.UTF-8",
        "de_DE.utf8",
        "fr_FR.UTF-8",
        "fr_FR.utf8",
        "de-DE",
        "German_Germany.1252",
        "de_DE",
        "fr_FR",
        NULL
    };
    for (int i = 0; candidates[i] != NULL; i++) {
        if (setlocale(LC_NUMERIC, candidates[i]) != NULL) {
            struct lconv *lc = localeconv();
            if (lc != NULL && lc->decimal_point != NULL &&
                    lc->decimal_point[0] == ',' &&
                    lc->decimal_point[1] == '\0') {
                return 1;
            }
        }
    }
    return 0;
}

void format_125_restore_c_locale(void) {
    setlocale(LC_NUMERIC, "C");
}
