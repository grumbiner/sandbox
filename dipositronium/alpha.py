from math import *


r = 0.5946*2
d = 0.5946*2
r0dot = 0
d0dot = 0
r0dd = 0
d0dd = 0

dt = 0.0001

for _ in range (0,10000):
  r += r0dot + dt*r0dd
  d += d0dot + dt*d0dd

  d0dot += d0dd * dt
  r0dot += r0dd * dt

  d0dd = 1./4/d/d - 2.*d*(d**2+r**2)**1.5 
  r0dd = 1./4/r/r - 2.*r*(d**2+r**2)**1.5 
  print(r - 0.5946, r0dot, r0dd, '   ',d - 0.5946, d0dot, d0dd)

