/* RaTeX's display list of a formula, or NULL if it can't be read, for Hekhal.Formula. */
#include <ratex.h>

char *hekhal_formula(const char *latex, int display)
{
    /* the text's own colour: no formula can ask for just this alpha */
    RatexColor own = {0, 0, 0, 0.5};
    RatexOptions options = {sizeof options, display, &own};
    return ratex_parse_and_layout(latex, &options).data;
}
