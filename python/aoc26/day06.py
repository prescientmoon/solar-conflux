import sys
import math

inputs = dict()

def connect(x, y):
	if x not in inputs:
		inputs[x] = set()
	inputs[x].add(y)

for line in sys.stdin:
	src, dests = line.split("-")
	src = int(src)
	dests = [ int(x) for x in dests.split(",")]
	for d in dests:
		connect(src, d)
		connect(d, src)
	
size = int(math.sqrt(len(inputs.keys())))
board = [[None for _ in range(size)] for _ in range(size)]
positions = dict()

def place(i, x, y):
	board[y][x] = i
	positions[i] = (x, y)

deltas = [(1, 0), (0, 1), (-1, 0), (0, -1)]
outvecs = [(0, -1), (1, 0), (0, 1), (-1, 0)]

def freeAt(i):
	free = [ x for x in inputs[i] if x not in positions ]
	return free

def checkPos(x, y):
	bad = board[y][x] is None
	if not bad:
		return
	raise Exception(f"Expected node at {x},{y}")

def checkStep(step):
	print(f"Checking step {step}")
	for i in range(0, size - 2 * step):
		checkPos(step, step + i)
		checkPos(step + i, step)
		checkPos(size - step - 1, step + i)
		checkPos(step + i, size - step - 1)

corner = None
for i in inputs:
	if len(freeAt(i)) == 2:
		corner = i
		break

assert corner is not None
place(corner, 0, 0)
pos = (0, 0)

for side in range(4):
	delta = deltas[side]
	for i in range(1, size):
		opos = pos
		prev = board[pos[1]][pos[0]]
		assert prev is not None
		pos = (pos[0] + delta[0], pos[1] + delta[1])
		next = None
		free = freeAt(prev)
		for f in free:
			to = inputs[f]
			if len(to) < 4:
				next = f
		if next is None:
			assert side == 3
			break
		assert next in inputs[prev]
		place(next, *pos)

checkStep(0)

for step in range(1, (size - 1) // 2):
	pos = (step, step)
	for side in range(4):
		delta = deltas[side]
		for i in range(step + 1, size - step):
			opos = pos
			pos = (pos[0] + delta[0], pos[1] + delta[1])

			adj = (pos[0] + outvecs[side][0], pos[1] + outvecs[side][1])
			adjIx = board[adj[1]][adj[0]]
			assert adjIx is not None
			remaining = freeAt(adjIx)

			assert len(remaining) == 1
			next = remaining[0]
			place(next, *pos)
	
	checkStep(step)

center = None
for i in inputs:
	if i not in positions:
		center = i
assert center is not None
board[(size-1)//2][(size-1)//2] = center
print(center)

coords = {}

def mul(a, b):
	return (a[0] * b[0], a[1] * b[1])
def scale(s, b):
	return (s * b[0], s * b[1])
def add(a, b):
	return (a[0] + b[0], a[1] + b[1])
def neg(a):
	return (-a[0], -a[1])
def sub(a, b):
	return add(a, neg(b))
def dot(a, b):
	return a[0] * b[0] + a[1] * b[1]
def norm(a):
	return math.sqrt(dot(a, a))
def apply(aff, pos):
	return add(
		add(
			scale(pos[0], aff[0]),
			scale(pos[1], aff[1])
		),
		aff[2]
	)
def invert(aff):
	det = (aff[0][0] * aff[1][1] - aff[0][1] * aff[1][0])
	iaff = [[0, 0], [0, 0], [0, 0]]
	iaff[0][0] = aff[1][1] / det
	iaff[1][1] = aff[0][0] / det
	iaff[0][1] = -aff[0][1] / det
	iaff[1][0] = -aff[1][0] / det
	iaff[2] = apply(iaff, neg(aff[2]))
	return iaff

def affineFromTriplet(a, b, c):
	return [ sub(b, a), sub(c, a), a ]

iaffine = invert(affineFromTriplet(positions[1], positions[2], positions[3]))
givenCoords = [ (47, 30), (29, 59), (56, 35) ]
givenAffine = affineFromTriplet(*givenCoords)

def decompose(i):
	return apply(givenAffine, apply(iaffine, positions[i]))

print(decompose(2026))
