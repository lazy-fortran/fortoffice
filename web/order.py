import re, glob, sys
# The browser build's sources: every file that the root modules need, from
# fortoffice and the dependencies fpm checked out, each after the files it
# uses; submodules after their parents.
#   order.py TOP ROOTS [SKIP]: one path a line.
top = sys.argv[1]
roots = sys.argv[2].lower().split(',')
skip = set(sys.argv[3].lower().split(',')) if len(sys.argv) > 3 and sys.argv[3] else set()
files = glob.glob(f'{top}/src/*.[fF]90') + glob.glob(f'{top}/build/dependencies/*/src/**/*.[fF]90', recursive=True) \
    + glob.glob(f'{top}/build/dependencies/fortui/web/*.f90')
USE = re.compile(r'^\s*use\s*(?:,\s*\w+\s*::)?\s*(\w+)', re.M | re.I)
home, uses, parent = {}, {}, {}
for f in files:
    s = open(f, errors='replace').read()
    for m in re.findall(r'^\s*module\s+(\w+)\s*(?:!.*)?$', s, re.M | re.I):
        if m.lower() != 'procedure':
            home.setdefault(m.lower(), f)
    for p, sub in re.findall(r'^\s*submodule\s*\(\s*(\w+)\s*\)\s*(\w+)', s, re.M | re.I):
        home[sub.lower()] = f
        parent[sub.lower()] = p.lower()
    uses[f] = set(u.lower() for u in USE.findall(s))
order, seen, done = [], set(), set()
def need(m):
    if m in skip or m not in home: return
    take(home[m])
def take(f):
    if f in seen: return
    seen.add(f)
    for u in sorted(uses[f]): need(u)
    for sub, par in parent.items():
        if home[sub] == f: need(par)
    order.append(f)
for r in roots: need(r)
grown = True
while grown:
    grown = False
    for sub, par in parent.items():
        if home.get(par) in seen and home[sub] not in seen and sub not in skip:
            take(home[sub]); grown = True
for f in order: print(f)
