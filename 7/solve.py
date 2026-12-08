from sympy import *

eqs = list(map(sympify, open("temp")))
vs = sorted(set().union(*(e.free_symbols for e in eqs)), key=str)

print("parse", flush=True)

sol = dict(zip(vs, next(iter(linsolve(eqs, vs)))))

print(sol[Symbol("p_shovel")].as_real_imag())
print(sol[Symbol("p_x")].as_real_imag())
