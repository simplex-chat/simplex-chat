#include <utility>
#include <vector>

#include <kiwi/kiwi.h>

#include "solver.h"

struct sv_solver {
  kiwi::Solver solver;
  std::vector<kiwi::Variable> vars;
  int used;
};

extern "C" sv_solver *sv_new(int capacity) {
  try {
    sv_solver *s = new sv_solver();
    s->vars.resize(static_cast<size_t>(capacity));
    s->used = 0;
    return s;
  } catch (...) {
    return nullptr;
  }
}

extern "C" void sv_free(sv_solver *s) {
  delete s;
}

extern "C" int sv_var(sv_solver *s) {
  return s->used < static_cast<int>(s->vars.size()) ? s->used++ : -1;
}

extern "C" int sv_add(sv_solver *s, int count, const int *vars, const double *coefs, double constant, int op, double strength) {
  try {
    std::vector<kiwi::Term> terms;
    terms.reserve(static_cast<size_t>(count));
    for (int k = 0; k < count; k++) terms.emplace_back(s->vars[static_cast<size_t>(vars[k])], coefs[k]);
    kiwi::Expression expression(std::move(terms), constant);
    kiwi::RelationalOperator relation = op < 0 ? kiwi::OP_LE : op > 0 ? kiwi::OP_GE : kiwi::OP_EQ;
    s->solver.addConstraint(kiwi::Constraint(expression, relation, strength < 0 ? kiwi::strength::required : strength));
    return 0;
  } catch (...) {
    return -1;
  }
}

extern "C" void sv_edit(sv_solver *s, int var, double strength) {
  try {
    s->solver.addEditVariable(s->vars[static_cast<size_t>(var)], strength);
  } catch (...) {
  }
}

extern "C" void sv_suggest(sv_solver *s, int var, double value) {
  try {
    s->solver.suggestValue(s->vars[static_cast<size_t>(var)], value);
  } catch (...) {
  }
}

extern "C" void sv_update(sv_solver *s) {
  try {
    s->solver.updateVariables();
  } catch (...) {
  }
}

extern "C" double sv_value(const sv_solver *s, int var) {
  return s->vars[static_cast<size_t>(var)].value();
}
