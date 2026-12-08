from z3 import Real, Solver, sat

solver = Solver()
solver.from_file("eqs.smt2")

result = solver.check()
if result == sat:
    model = solver.model()

    x, y = model.eval(Real("Xx")), model.eval(Real("Xy"))
    print(f"{x},{y}")
