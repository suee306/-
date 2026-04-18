#include <windows.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <math.h>
#include <errno.h>

#define INPUT_SIZE 512
#define PI 3.14159265358979323846

#define ID_EDIT_EXPR 101
#define ID_BUTTON_CALC 102
#define ID_STATIC_RESULT 103
#define ID_MENU_EXIT 201
#define ID_MENU_ABOUT 202
#define ID_MENU_HISTORY_VIEW 203
#define ID_MENU_HISTORY_CLEAR 204
#define ID_MENU_CUSTOM_FUNCTIONS 205

#define ID_CF_EDIT_NAME 301
#define ID_CF_EDIT_EXPR 302
#define ID_CF_BUTTON_SAVE 303
#define ID_CF_BUTTON_CLOSE 304
#define ID_CF_STATIC_LIST 305

#define ID_KEY_SIN 1001
#define ID_KEY_COS 1002
#define ID_KEY_TAN 1003
#define ID_KEY_AC 1004
#define ID_KEY_LOG 1005
#define ID_KEY_EXP 1006
#define ID_KEY_SQRT 1007
#define ID_KEY_DIV 1008
#define ID_KEY_7 1009
#define ID_KEY_8 1010
#define ID_KEY_9 1011
#define ID_KEY_MUL 1012
#define ID_KEY_4 1013
#define ID_KEY_5 1014
#define ID_KEY_6 1015
#define ID_KEY_SUB 1016
#define ID_KEY_1 1017
#define ID_KEY_2 1018
#define ID_KEY_3 1019
#define ID_KEY_ADD 1020
#define ID_KEY_0 1021
#define ID_KEY_DOT 1022
#define ID_KEY_PI 1023
#define ID_KEY_EQUAL 1024

#define HISTORY_MAX 100
#define HISTORY_TEXT_LEN 256
#define USER_FUNC_MAX 20
#define USER_FUNC_NAME_LEN 32
#define USER_FUNC_EXPR_LEN 256

typedef enum {
    CALC_OK = 0,
    CALC_ERR_SYNTAX,
    CALC_ERR_DIV_ZERO,
    CALC_ERR_DOMAIN,
    CALC_ERR_OVERFLOW,
    CALC_ERR_UNKNOWN_FUNC,
    CALC_ERR_EMPTY_EXPR
} CalcError;

typedef struct {
    const char *src;
    size_t pos;
    CalcError err;
    char err_msg[128];
} Parser;

typedef double (*CustomUnaryFn)(double);
typedef double (*CustomBinaryFn)(double, double);

typedef struct {
    const char *name;
    int arg_count;
    CustomUnaryFn unary;
    CustomBinaryFn binary;
} CustomFunction;

typedef struct {
    char name[USER_FUNC_NAME_LEN];
    char expr[USER_FUNC_EXPR_LEN];
} UserCustomFunction;

static HWND g_editExpr = NULL;
static HWND g_staticResult = NULL;
static HWND g_staticExpressionValue = NULL;
static HWND g_staticResultValue = NULL;
static HWND g_btnDeg = NULL;
static HWND g_btnRad = NULL;

static int g_is_degree_mode = 1;

static HWND g_cfWnd = NULL;
static HWND g_cfEditName = NULL;
static HWND g_cfEditExpr = NULL;
static HWND g_cfStaticList = NULL;

static UserCustomFunction g_user_funcs[USER_FUNC_MAX];
static int g_user_func_count = 0;
static int g_eval_depth = 0;

static char g_history[HISTORY_MAX][HISTORY_TEXT_LEN];
static int g_history_count = 0;

static void history_add(const char *expr, const char *result) {
    char line[HISTORY_TEXT_LEN];
    snprintf(line, sizeof(line), "%s = %s", expr, result);

    if (g_history_count < HISTORY_MAX) {
        snprintf(g_history[g_history_count], HISTORY_TEXT_LEN, "%s", line);
        g_history_count++;
    } else {
        for (int i = 1; i < HISTORY_MAX; ++i) {
            snprintf(g_history[i - 1], HISTORY_TEXT_LEN, "%s", g_history[i]);
        }
        snprintf(g_history[HISTORY_MAX - 1], HISTORY_TEXT_LEN, "%s", line);
    }
}

static void history_clear(void) {
    g_history_count = 0;
}

static void history_show(HWND hwnd) {
    if (g_history_count == 0) {
        MessageBoxA(hwnd, "No history records yet.", "History", MB_OK | MB_ICONINFORMATION);
        return;
    }

    char buf[8192];
    buf[0] = '\0';
    for (int i = 0; i < g_history_count; ++i) {
        char line[320];
        snprintf(line, sizeof(line), "%d. %s\r\n", i + 1, g_history[i]);
        if (strlen(buf) + strlen(line) + 1 < sizeof(buf)) {
            strcat(buf, line);
        }
    }

    MessageBoxA(hwnd, buf, "History", MB_OK | MB_ICONINFORMATION);
}

static CalcError evaluate(const char *expr, double *out, char *err_msg, size_t err_msg_size);

static void refresh_custom_function_list_ui(void) {
    if (!g_cfStaticList) return;

    char text[4096];
    snprintf(text, sizeof(text), "Built-in custom: square(x), cube(x), avg(a,b)\r\n\r\nSaved user custom functions:\r\n");

    if (g_user_func_count == 0) {
        strncat(text, "(none)", sizeof(text) - strlen(text) - 1);
    } else {
        for (int i = 0; i < g_user_func_count; ++i) {
            char line[360];
            snprintf(line, sizeof(line), "%d) %s(x,y) = %s\r\n", i + 1, g_user_funcs[i].name, g_user_funcs[i].expr);
            if (strlen(text) + strlen(line) + 1 < sizeof(text)) strcat(text, line);
        }
    }

    SetWindowTextA(g_cfStaticList, text);
}

static int is_valid_custom_name(const char *name) {
    if (!name[0]) return 0;
    if (!isalpha((unsigned char)name[0])) return 0;

    for (size_t i = 1; name[i]; ++i) {
        if (!isalnum((unsigned char)name[i]) && name[i] != '_') return 0;
    }
    return 1;
}

static int replace_vars_with_values(const char *src, double x, double y, char *out, size_t out_size) {
    char xbuf[64], ybuf[64];
    snprintf(xbuf, sizeof(xbuf), "(%.15g)", x);
    snprintf(ybuf, sizeof(ybuf), "(%.15g)", y);

    size_t j = 0;
    for (size_t i = 0; src[i] != '\0'; ++i) {
        char c = src[i];
        int prev_ok = (i == 0) || !(isalnum((unsigned char)src[i - 1]) || src[i - 1] == '_');
        int next_ok = (src[i + 1] == '\0') || !(isalnum((unsigned char)src[i + 1]) || src[i + 1] == '_');

        if (c == 'x' && prev_ok && next_ok) {
            size_t need = strlen(xbuf);
            if (j + need >= out_size) return 0;
            memcpy(out + j, xbuf, need);
            j += need;
            continue;
        }
        if (c == 'y' && prev_ok && next_ok) {
            size_t need = strlen(ybuf);
            if (j + need >= out_size) return 0;
            memcpy(out + j, ybuf, need);
            j += need;
            continue;
        }

        if (j + 1 >= out_size) return 0;
        out[j++] = c;
    }

    out[j] = '\0';
    return 1;
}

static void set_error(Parser *p, CalcError err, const char *msg);
static void input_sanitize(char *s);
LRESULT CALLBACK CustomFuncWndProc(HWND hwnd, UINT msg, WPARAM wParam, LPARAM lParam);

static int call_user_custom_function(Parser *p, const char *func, double arg1, double arg2, int has_second_arg, double *out) {
    for (int i = 0; i < g_user_func_count; ++i) {
        if (strcmp(g_user_funcs[i].name, func) != 0) continue;

        if (!has_second_arg) {
            set_error(p, CALC_ERR_SYNTAX, "user custom function needs 2 args: name(a,b)");
            return 1;
        }

        if (g_eval_depth > 10) {
            set_error(p, CALC_ERR_SYNTAX, "custom function recursion too deep");
            return 1;
        }

        char expanded[INPUT_SIZE * 2];
        if (!replace_vars_with_values(g_user_funcs[i].expr, arg1, arg2, expanded, sizeof(expanded))) {
            set_error(p, CALC_ERR_OVERFLOW, "expanded custom expression too long");
            return 1;
        }

        char err[128];
        g_eval_depth++;
        CalcError e = evaluate(expanded, out, err, sizeof(err));
        g_eval_depth--;

        if (e != CALC_OK) set_error(p, e, err);
        return 1;
    }
    return 0;
}

static void show_custom_functions_window(HWND hwnd) {
    if (g_cfWnd) {
        ShowWindow(g_cfWnd, SW_SHOW);
        SetForegroundWindow(g_cfWnd);
        return;
    }

    const char *className = "CustomFunctionConfigWindow";
    WNDCLASSA wc = {0};
    wc.lpfnWndProc = CustomFuncWndProc;
    wc.hInstance = GetModuleHandleA(NULL);
    wc.lpszClassName = className;
    wc.hCursor = LoadCursor(NULL, IDC_ARROW);
    wc.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);
    RegisterClassA(&wc);

    g_cfWnd = CreateWindowExA(WS_EX_TOOLWINDOW, className, "Custom Function Config",
        WS_OVERLAPPED | WS_CAPTION | WS_SYSMENU | WS_MINIMIZEBOX,
        CW_USEDEFAULT, CW_USEDEFAULT, 710, 400,
        hwnd, NULL, GetModuleHandleA(NULL), NULL);

    ShowWindow(g_cfWnd, SW_SHOW);
    UpdateWindow(g_cfWnd);
    return;
    const char *text =
        "Custom Function Center\n\n"
        "How to add new custom functions in code:\n"
        "1) Implement function body:\n"
        "   static double fn_name(double x) { ... }\n"
        "   or static double fn_name(double a, double b) { ... }\n\n"
        "2) Register in g_custom_functions:\n"
        "   { \"name\", 1, fn_name, NULL }\n"
        "   { \"name\", 2, NULL, fn_name }\n\n"
        "Current custom functions:\n"
        "- square(x)\n"
        "- cube(x)\n"
        "- avg(a,b)\n\n"
        "Examples:\n"
        "square(5), cube(3), avg(10,20)";

    MessageBoxA(hwnd, text, "Custom Functions", MB_OK | MB_ICONINFORMATION);
}

LRESULT CALLBACK CustomFuncWndProc(HWND hwnd, UINT msg, WPARAM wParam, LPARAM lParam) {
    (void)lParam;
    switch (msg) {
        case WM_CREATE:
            CreateWindowA("STATIC", "Function name:", WS_CHILD | WS_VISIBLE,
                16, 16, 100, 20, hwnd, NULL, NULL, NULL);

            g_cfEditName = CreateWindowA("EDIT", "", WS_CHILD | WS_VISIBLE | WS_BORDER | ES_AUTOHSCROLL,
                120, 14, 180, 24, hwnd, (HMENU)ID_CF_EDIT_NAME, NULL, NULL);

            CreateWindowA("STATIC", "Expression (use x,y):", WS_CHILD | WS_VISIBLE,
                16, 50, 140, 20, hwnd, NULL, NULL, NULL);

            g_cfEditExpr = CreateWindowA("EDIT", "", WS_CHILD | WS_VISIBLE | WS_BORDER | ES_AUTOHSCROLL,
                160, 48, 360, 24, hwnd, (HMENU)ID_CF_EDIT_EXPR, NULL, NULL);

            CreateWindowA("BUTTON", "Save", WS_CHILD | WS_VISIBLE | BS_PUSHBUTTON,
                530, 47, 70, 26, hwnd, (HMENU)ID_CF_BUTTON_SAVE, NULL, NULL);

            CreateWindowA("BUTTON", "Close", WS_CHILD | WS_VISIBLE | BS_PUSHBUTTON,
                605, 47, 70, 26, hwnd, (HMENU)ID_CF_BUTTON_CLOSE, NULL, NULL);

            g_cfStaticList = CreateWindowA("STATIC", "", WS_CHILD | WS_VISIBLE | SS_LEFT,
                16, 88, 660, 260, hwnd, (HMENU)ID_CF_STATIC_LIST, NULL, NULL);

            refresh_custom_function_list_ui();
            break;

        case WM_COMMAND: {
            int id = LOWORD(wParam);
            if (id == ID_CF_BUTTON_SAVE) {
                char name[USER_FUNC_NAME_LEN];
                char expr[USER_FUNC_EXPR_LEN];
                GetWindowTextA(g_cfEditName, name, USER_FUNC_NAME_LEN);
                GetWindowTextA(g_cfEditExpr, expr, USER_FUNC_EXPR_LEN);
                input_sanitize(name);
                input_sanitize(expr);

                if (!is_valid_custom_name(name)) {
                    MessageBoxA(hwnd, "Invalid name. Use letters/digits/_ and start with letter.", "Error", MB_OK | MB_ICONERROR);
                    break;
                }
                if (!expr[0]) {
                    MessageBoxA(hwnd, "Expression cannot be empty.", "Error", MB_OK | MB_ICONERROR);
                    break;
                }

                int idx = -1;
                for (int i = 0; i < g_user_func_count; ++i) {
                    if (strcmp(g_user_funcs[i].name, name) == 0) {
                        idx = i;
                        break;
                    }
                }

                if (idx < 0) {
                    if (g_user_func_count >= USER_FUNC_MAX) {
                        MessageBoxA(hwnd, "Custom function list is full.", "Error", MB_OK | MB_ICONERROR);
                        break;
                    }
                    idx = g_user_func_count++;
                }

                snprintf(g_user_funcs[idx].name, USER_FUNC_NAME_LEN, "%s", name);
                snprintf(g_user_funcs[idx].expr, USER_FUNC_EXPR_LEN, "%s", expr);

                refresh_custom_function_list_ui();
                SetWindowTextA(g_cfEditExpr, "");
                MessageBoxA(hwnd, "Saved successfully. Use it as: name(a,b)", "Custom Functions", MB_OK | MB_ICONINFORMATION);
            } else if (id == ID_CF_BUTTON_CLOSE) {
                DestroyWindow(hwnd);
            }
            break;
        }

        case WM_DESTROY:
            g_cfWnd = NULL;
            g_cfEditName = NULL;
            g_cfEditExpr = NULL;
            g_cfStaticList = NULL;
            break;

        default:
            return DefWindowProc(hwnd, msg, wParam, lParam);
    }
    return 0;
}

static void input_sanitize(char *s) {
    size_t start = 0;
    size_t len = strlen(s);
    while (isspace((unsigned char)s[start])) start++;

    size_t end = len;
    while (end > start && isspace((unsigned char)s[end - 1])) end--;

    if (end > start && s[end - 1] == '=') {
        end--;
        while (end > start && isspace((unsigned char)s[end - 1])) end--;
    }

    if (start > 0 || end < len) {
        memmove(s, s + start, end - start);
    }
    s[end - start] = '\0';
}

static double fn_square(double x) { return x * x; }
static double fn_cube(double x) { return x * x * x; }
static double fn_avg(double a, double b) { return (a + b) / 2.0; }

static const CustomFunction g_custom_functions[] = {
    { "square", 1, fn_square, NULL },
    { "cube",   1, fn_cube,   NULL },
    { "avg",    2, NULL,      fn_avg }
};

static int custom_function_count(void) {
    return (int)(sizeof(g_custom_functions) / sizeof(g_custom_functions[0]));
}

static void set_error(Parser *p, CalcError err, const char *msg);

static int call_custom_function(Parser *p, const char *func, double arg1, double arg2, int has_second_arg, double *out) {
    for (int i = 0; i < custom_function_count(); ++i) {
        const CustomFunction *item = &g_custom_functions[i];
        if (strcmp(item->name, func) != 0) {
            continue;
        }

        if (item->arg_count == 1) {
            if (has_second_arg) {
                set_error(p, CALC_ERR_SYNTAX, "too many arguments for custom unary function");
                return 1;
            }
            *out = item->unary(arg1);
            return 1;
        }

        if (item->arg_count == 2) {
            if (!has_second_arg) {
                set_error(p, CALC_ERR_SYNTAX, "custom binary function needs 2 arguments");
                return 1;
            }
            *out = item->binary(arg1, arg2);
            return 1;
        }
    }

    return 0;
}

static void set_error(Parser *p, CalcError err, const char *msg) {
    if (p->err == CALC_OK) {
        p->err = err;
        snprintf(p->err_msg, sizeof(p->err_msg), "%s", msg);
    }
}

static void skip_spaces(Parser *p) {
    while (isspace((unsigned char)p->src[p->pos])) p->pos++;
}

static int match_char(Parser *p, char c) {
    skip_spaces(p);
    if (p->src[p->pos] == c) {
        p->pos++;
        return 1;
    }
    return 0;
}

static double parse_expression(Parser *p);

static int parse_identifier(Parser *p, char *buf, size_t buf_size) {
    skip_spaces(p);
    size_t i = 0;
    if (!isalpha((unsigned char)p->src[p->pos])) return 0;

    while (isalpha((unsigned char)p->src[p->pos])) {
        if (i + 1 < buf_size) buf[i++] = (char)tolower((unsigned char)p->src[p->pos]);
        p->pos++;
    }
    buf[i] = '\0';
    return 1;
}

static double apply_function(Parser *p, const char *func, double arg1, double arg2, int has_second_arg) {
    errno = 0;
    if (strcmp(func, "sin") == 0) return sin(g_is_degree_mode ? arg1 * PI / 180.0 : arg1);
    if (strcmp(func, "cos") == 0) return cos(g_is_degree_mode ? arg1 * PI / 180.0 : arg1);
    if (strcmp(func, "tan") == 0) return tan(g_is_degree_mode ? arg1 * PI / 180.0 : arg1);
    if (strcmp(func, "asin") == 0) {
        if (arg1 < -1.0 || arg1 > 1.0) return set_error(p, CALC_ERR_DOMAIN, "asin argument out of domain [-1,1]"), 0.0;
        return asin(arg1);
    }
    if (strcmp(func, "acos") == 0) {
        if (arg1 < -1.0 || arg1 > 1.0) return set_error(p, CALC_ERR_DOMAIN, "acos argument out of domain [-1,1]"), 0.0;
        return acos(arg1);
    }
    if (strcmp(func, "atan") == 0) return atan(arg1);
    if (strcmp(func, "sqrt") == 0) {
        if (arg1 < 0.0) return set_error(p, CALC_ERR_DOMAIN, "sqrt argument must be >= 0"), 0.0;
        return sqrt(arg1);
    }
    if (strcmp(func, "ln") == 0) {
        if (arg1 <= 0.0) return set_error(p, CALC_ERR_DOMAIN, "ln argument must be > 0"), 0.0;
        return log(arg1);
    }
    if (strcmp(func, "log") == 0) {
        if (arg1 <= 0.0) return set_error(p, CALC_ERR_DOMAIN, "log argument must be > 0"), 0.0;
        return log10(arg1);
    }
    if (strcmp(func, "exp") == 0) return exp(arg1);
    if (strcmp(func, "abs") == 0) return fabs(arg1);
    if (strcmp(func, "pow") == 0) {
        if (!has_second_arg) return set_error(p, CALC_ERR_SYNTAX, "pow needs two arguments, e.g. pow(2,3)"), 0.0;
        return pow(arg1, arg2);
    }
    double user_custom_result = 0.0;
    if (call_user_custom_function(p, func, arg1, arg2, has_second_arg, &user_custom_result)) {
        return user_custom_result;
    }

    double custom_result = 0.0;
    if (call_custom_function(p, func, arg1, arg2, has_second_arg, &custom_result)) {
        return custom_result;
    }

    set_error(p, CALC_ERR_UNKNOWN_FUNC, "unknown function");
    return 0.0;
}

static double parse_number(Parser *p) {
    skip_spaces(p);
    char *end_ptr;
    errno = 0;
    double value = strtod(p->src + p->pos, &end_ptr);
    if (end_ptr == p->src + p->pos) return set_error(p, CALC_ERR_SYNTAX, "failed to parse number"), 0.0;
    if (errno == ERANGE) return set_error(p, CALC_ERR_OVERFLOW, "number out of range"), 0.0;
    p->pos = (size_t)(end_ptr - p->src);
    return value;
}

static double parse_primary(Parser *p) {
    skip_spaces(p);
    if (match_char(p, '(')) {
        double value = parse_expression(p);
        if (!match_char(p, ')')) return set_error(p, CALC_ERR_SYNTAX, "missing right parenthesis ')'"), 0.0;
        return value;
    }

    if (isalpha((unsigned char)p->src[p->pos])) {
        char func[32];
        if (!parse_identifier(p, func, sizeof(func))) return set_error(p, CALC_ERR_SYNTAX, "failed to parse function name"), 0.0;

        if (strcmp(func, "pi") == 0) return PI;
        if (strcmp(func, "e") == 0) return exp(1.0);

        if (!match_char(p, '(')) return set_error(p, CALC_ERR_SYNTAX, "function call missing '('") ,0.0;

        double arg1 = parse_expression(p), arg2 = 0.0;
        int has_second_arg = 0;
        if (match_char(p, ',')) {
            has_second_arg = 1;
            arg2 = parse_expression(p);
        }
        if (!match_char(p, ')')) return set_error(p, CALC_ERR_SYNTAX, "function call missing ')'"), 0.0;

        return apply_function(p, func, arg1, arg2, has_second_arg);
    }

    if (isdigit((unsigned char)p->src[p->pos]) || p->src[p->pos] == '.') return parse_number(p);
    return set_error(p, CALC_ERR_SYNTAX, "unrecognized symbol"), 0.0;
}

static double parse_unary(Parser *p) {
    skip_spaces(p);
    if (match_char(p, '+')) return parse_unary(p);
    if (match_char(p, '-')) return -parse_unary(p);
    return parse_primary(p);
}

static double parse_power(Parser *p) {
    double left = parse_unary(p);
    if (p->err != CALC_OK) return 0.0;
    if (match_char(p, '^')) {
        double right = parse_power(p);
        if (p->err != CALC_OK) return 0.0;
        errno = 0;
        double result = pow(left, right);
        if (errno == ERANGE || isinf(result)) return set_error(p, CALC_ERR_OVERFLOW, "power result overflow"), 0.0;
        if (isnan(result)) return set_error(p, CALC_ERR_DOMAIN, "invalid power operands"), 0.0;
        return result;
    }
    return left;
}

static double parse_term(Parser *p) {
    double value = parse_power(p);
    if (p->err != CALC_OK) return 0.0;
    while (1) {
        if (match_char(p, '*')) {
            double rhs = parse_power(p);
            if (p->err != CALC_OK) return 0.0;
            value *= rhs;
        } else if (match_char(p, '/')) {
            double rhs = parse_power(p);
            if (p->err != CALC_OK) return 0.0;
            if (rhs == 0.0) return set_error(p, CALC_ERR_DIV_ZERO, "division by zero"), 0.0;
            value /= rhs;
        } else break;
    }
    return value;
}

static double parse_expression(Parser *p) {
    double value = parse_term(p);
    if (p->err != CALC_OK) return 0.0;
    while (1) {
        if (match_char(p, '+')) {
            double rhs = parse_term(p);
            if (p->err != CALC_OK) return 0.0;
            value += rhs;
        } else if (match_char(p, '-')) {
            double rhs = parse_term(p);
            if (p->err != CALC_OK) return 0.0;
            value -= rhs;
        } else break;
    }
    return value;
}

static CalcError evaluate(const char *expr, double *out, char *err_msg, size_t err_msg_size) {
    Parser p = { expr, 0, CALC_OK, "" };
    skip_spaces(&p);
    if (p.src[p.pos] == '\0') {
        snprintf(err_msg, err_msg_size, "empty expression");
        return CALC_ERR_EMPTY_EXPR;
    }

    double value = parse_expression(&p);
    if (p.err != CALC_OK) {
        snprintf(err_msg, err_msg_size, "%s (at position: %zu)", p.err_msg, p.pos + 1);
        return p.err;
    }

    skip_spaces(&p);
    if (p.src[p.pos] != '\0') {
        snprintf(err_msg, err_msg_size, "extra characters at end of expression (at position: %zu)", p.pos + 1);
        return CALC_ERR_SYNTAX;
    }

    if (isnan(value)) {
        snprintf(err_msg, err_msg_size, "invalid result (NaN)");
        return CALC_ERR_DOMAIN;
    }
    if (isinf(value)) {
        snprintf(err_msg, err_msg_size, "result overflow (Inf)");
        return CALC_ERR_OVERFLOW;
    }

    *out = value;
    return CALC_OK;
}

static void refresh_display_from_input(void) {
    char expr[INPUT_SIZE];
    GetWindowTextA(g_editExpr, expr, INPUT_SIZE);

    if (g_staticExpressionValue) {
        SetWindowTextA(g_staticExpressionValue, expr[0] ? expr : "0");
    }
}

static void append_to_expression(const char *text) {
    char expr[INPUT_SIZE];
    GetWindowTextA(g_editExpr, expr, INPUT_SIZE);

    size_t left = strlen(expr);
    size_t add = strlen(text);
    if (left + add >= INPUT_SIZE - 1) return;

    strcat(expr, text);
    SetWindowTextA(g_editExpr, expr);
    refresh_display_from_input();
}

static void clear_expression(void) {
    SetWindowTextA(g_editExpr, "");
    if (g_staticResultValue) SetWindowTextA(g_staticResultValue, "0");
    refresh_display_from_input();
}

static void run_calculation(void) {
    char expr[INPUT_SIZE], err[128], resultText[256], valueText[64];
    double result = 0.0;

    GetWindowTextA(g_editExpr, expr, INPUT_SIZE);
    input_sanitize(expr);
    SetWindowTextA(g_editExpr, expr);
    if (g_staticExpressionValue) SetWindowTextA(g_staticExpressionValue, expr[0] ? expr : "0");

    CalcError e = evaluate(expr, &result, err, sizeof(err));

    if (e == CALC_OK) {
        snprintf(resultText, sizeof(resultText), "Result: %.12g", result);
        snprintf(valueText, sizeof(valueText), "%.12g", result);
        history_add(expr, valueText);
        if (g_staticResultValue) SetWindowTextA(g_staticResultValue, valueText);
    } else {
        snprintf(resultText, sizeof(resultText), "Error: %s", err);
        if (g_staticResultValue) SetWindowTextA(g_staticResultValue, resultText);
    }

    SetWindowTextA(g_staticResult, resultText);
}

static HMENU create_app_menu(void) {
    HMENU bar = CreateMenu();
    HMENU fileMenu = CreatePopupMenu();
    HMENU historyMenu = CreatePopupMenu();
    HMENU helpMenu = CreatePopupMenu();
    AppendMenuA(fileMenu, MF_STRING, ID_MENU_EXIT, "Exit");
    AppendMenuA(historyMenu, MF_STRING, ID_MENU_HISTORY_VIEW, "View History");
    AppendMenuA(historyMenu, MF_STRING, ID_MENU_HISTORY_CLEAR, "Clear History");
    AppendMenuA(helpMenu, MF_STRING, ID_MENU_CUSTOM_FUNCTIONS, "Custom Functions");
    AppendMenuA(helpMenu, MF_STRING, ID_MENU_ABOUT, "About");
    AppendMenuA(bar, MF_POPUP, (UINT_PTR)fileMenu, "File");
    AppendMenuA(bar, MF_POPUP, (UINT_PTR)historyMenu, "History");
    AppendMenuA(bar, MF_POPUP, (UINT_PTR)helpMenu, "Help");
    return bar;
}

LRESULT CALLBACK WndProc(HWND hwnd, UINT msg, WPARAM wParam, LPARAM lParam) {
    (void)lParam;
    switch (msg) {
        case WM_CREATE: {
            CreateWindowA("STATIC", "Precision Editorial", WS_CHILD | WS_VISIBLE,
                24, 10, 240, 22, hwnd, NULL, NULL, NULL);

            CreateWindowA("STATIC", "Expression", WS_CHILD | WS_VISIBLE,
                24, 38, 120, 20, hwnd, NULL, NULL, NULL);

            g_staticExpressionValue = CreateWindowA("STATIC", "0", WS_CHILD | WS_VISIBLE | SS_RIGHT,
                24, 60, 652, 54, hwnd, NULL, NULL, NULL);

            CreateWindowA("STATIC", "Calculation Output", WS_CHILD | WS_VISIBLE,
                24, 122, 160, 20, hwnd, NULL, NULL, NULL);

            g_staticResultValue = CreateWindowA("STATIC", "0", WS_CHILD | WS_VISIBLE | SS_RIGHT,
                24, 144, 652, 60, hwnd, NULL, NULL, NULL);

            g_editExpr = CreateWindowA("EDIT", "", WS_CHILD | WS_VISIBLE | WS_BORDER | ES_AUTOHSCROLL,
                24, 214, 468, 30, hwnd, (HMENU)ID_EDIT_EXPR, NULL, NULL);
            SendMessageA(g_editExpr, EM_SETLIMITTEXT, INPUT_SIZE - 1, 0);

            CreateWindowA("BUTTON", "=", WS_CHILD | WS_VISIBLE | BS_PUSHBUTTON,
                500, 214, 176, 30, hwnd, (HMENU)ID_BUTTON_CALC, NULL, NULL);

            g_staticResult = CreateWindowA("STATIC", "Result:", WS_CHILD | WS_VISIBLE | SS_LEFT,
                24, 250, 652, 20, hwnd, (HMENU)ID_STATIC_RESULT, NULL, NULL);

            g_btnDeg = CreateWindowA("BUTTON", "Deg", WS_CHILD | WS_VISIBLE | BS_PUSHBUTTON,
                24, 278, 56, 28, hwnd, (HMENU)1101, NULL, NULL);
            g_btnRad = CreateWindowA("BUTTON", "Rad", WS_CHILD | WS_VISIBLE | BS_PUSHBUTTON,
                84, 278, 56, 28, hwnd, (HMENU)1102, NULL, NULL);

            const char *labels[24] = {
                "sin(", "cos(", "tan(", "AC",
                "log(", "exp(", "sqrt(", "/",
                "7", "8", "9", "*",
                "4", "5", "6", "-",
                "1", "2", "3", "+",
                "0", ".", "pi", "="
            };
            const int ids[24] = {
                ID_KEY_SIN, ID_KEY_COS, ID_KEY_TAN, ID_KEY_AC,
                ID_KEY_LOG, ID_KEY_EXP, ID_KEY_SQRT, ID_KEY_DIV,
                ID_KEY_7, ID_KEY_8, ID_KEY_9, ID_KEY_MUL,
                ID_KEY_4, ID_KEY_5, ID_KEY_6, ID_KEY_SUB,
                ID_KEY_1, ID_KEY_2, ID_KEY_3, ID_KEY_ADD,
                ID_KEY_0, ID_KEY_DOT, ID_KEY_PI, ID_KEY_EQUAL
            };

            int startX = 24, startY = 318, w = 160, h = 44, gap = 8;
            for (int i = 0; i < 24; ++i) {
                int row = i / 4;
                int col = i % 4;
                CreateWindowA("BUTTON", labels[i], WS_CHILD | WS_VISIBLE | BS_PUSHBUTTON,
                    startX + col * (w + gap), startY + row * (h + gap), w, h,
                    hwnd, (HMENU)(INT_PTR)ids[i], NULL, NULL);
            }

            refresh_display_from_input();
            break;
        }

        case WM_COMMAND: {
            int id = LOWORD(wParam);
            switch (id) {
                case ID_BUTTON_CALC:
                case ID_KEY_EQUAL:
                    run_calculation();
                    break;
                case ID_MENU_EXIT:
                    DestroyWindow(hwnd);
                    break;
                case ID_MENU_HISTORY_VIEW:
                    history_show(hwnd);
                    break;
                case ID_MENU_HISTORY_CLEAR:
                    history_clear();
                    SetWindowTextA(g_staticResult, "Result: (history cleared)");
                    break;
                case ID_MENU_CUSTOM_FUNCTIONS:
                    show_custom_functions_window(hwnd);
                    break;
                case ID_MENU_ABOUT:
                    MessageBoxA(hwnd,
                        "Scientific Calculator\nModern keypad UI + all existing features kept.",
                        "About", MB_OK | MB_ICONINFORMATION);
                    break;
                case 1101:
                    g_is_degree_mode = 1;
                    SetWindowTextA(g_staticResult, "Mode: DEG");
                    break;
                case 1102:
                    g_is_degree_mode = 0;
                    SetWindowTextA(g_staticResult, "Mode: RAD");
                    break;
                case ID_KEY_AC: clear_expression(); break;
                case ID_KEY_SIN: append_to_expression("sin("); break;
                case ID_KEY_COS: append_to_expression("cos("); break;
                case ID_KEY_TAN: append_to_expression("tan("); break;
                case ID_KEY_LOG: append_to_expression("log("); break;
                case ID_KEY_EXP: append_to_expression("exp("); break;
                case ID_KEY_SQRT: append_to_expression("sqrt("); break;
                case ID_KEY_DIV: append_to_expression("/"); break;
                case ID_KEY_MUL: append_to_expression("*"); break;
                case ID_KEY_SUB: append_to_expression("-"); break;
                case ID_KEY_ADD: append_to_expression("+"); break;
                case ID_KEY_DOT: append_to_expression("."); break;
                case ID_KEY_PI: append_to_expression("pi"); break;
                case ID_KEY_0: append_to_expression("0"); break;
                case ID_KEY_1: append_to_expression("1"); break;
                case ID_KEY_2: append_to_expression("2"); break;
                case ID_KEY_3: append_to_expression("3"); break;
                case ID_KEY_4: append_to_expression("4"); break;
                case ID_KEY_5: append_to_expression("5"); break;
                case ID_KEY_6: append_to_expression("6"); break;
                case ID_KEY_7: append_to_expression("7"); break;
                case ID_KEY_8: append_to_expression("8"); break;
                case ID_KEY_9: append_to_expression("9"); break;
                default:
                    break;
            }
            break;
        }

        case WM_DESTROY:
            PostQuitMessage(0);
            break;

        default:
            return DefWindowProc(hwnd, msg, wParam, lParam);
    }
    return 0;
}

int WINAPI WinMain(HINSTANCE hInstance, HINSTANCE hPrevInstance, LPSTR lpCmdLine, int nCmdShow) {
    (void)hPrevInstance;
    (void)lpCmdLine;

    const char CLASS_NAME[] = "ScientificCalculatorGUI";
    WNDCLASSA wc = {0};
    wc.lpfnWndProc = WndProc;
    wc.hInstance = hInstance;
    wc.lpszClassName = CLASS_NAME;
    wc.hCursor = LoadCursor(NULL, IDC_ARROW);
    wc.hbrBackground = (HBRUSH)(COLOR_WINDOW + 1);

    if (!RegisterClassA(&wc)) return 1;

    HWND hwnd = CreateWindowExA(0, CLASS_NAME, "Scientific Calculator",
        WS_OVERLAPPEDWINDOW,
        CW_USEDEFAULT, CW_USEDEFAULT, 720, 620,
        NULL, create_app_menu(), hInstance, NULL);

    if (!hwnd) return 1;

    ShowWindow(hwnd, nCmdShow);
    UpdateWindow(hwnd);

    MSG msg;
    while (GetMessage(&msg, NULL, 0, 0)) {
        TranslateMessage(&msg);
        DispatchMessage(&msg);
    }
    return (int)msg.wParam;
}
