#ifndef F1_SOLVER_H
#define F1_SOLVER_H

#ifdef __cplusplus
extern "C" {
#endif

#define SV_REQUIRED (-1.0)
#define SV_STRONG 1000000.0
#define SV_NATURAL 10000.0
#define SV_MEDIUM 1000.0
#define SV_WEAK 1.0

typedef struct sv_solver sv_solver;

sv_solver *sv_new(int capacity);
void sv_free(sv_solver *s);
int sv_var(sv_solver *s);
int sv_add(sv_solver *s, int count, const int *vars, const double *coefs, double constant, int op, double strength);
void sv_edit(sv_solver *s, int var, double strength);
void sv_suggest(sv_solver *s, int var, double value);
void sv_update(sv_solver *s);
double sv_value(const sv_solver *s, int var);

#ifdef __cplusplus
}
#endif

#endif
