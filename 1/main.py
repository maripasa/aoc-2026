print((lambda x: (x[0]*x[1]*x[3], x[-1]*x[-2]*x[-3]))(list(next(zip(*(__import__("collections").Counter(map(int, open("input").read().split())).most_common()))))))
