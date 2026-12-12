import sys
import heapq

commands = []

puzzle = "".join(list(sys.stdin))
rooms = dict()

def parseGrid(grid):
	rows = []
	for line in grid.split("\n"):
		row = []
		for c in line:
			row.append(c)
		rows.append(row)
	return rows

for room in puzzle.split("\n\n\n"):
	header, rec, mun = [ x.strip() for x in room.split("\n\n") ]
	name = header[6]
	assert name not in rooms
	rec = parseGrid(rec)
	mun = parseGrid(mun)
	rooms[name] = (rec, mun)

def add(a, b):
	return (a[0] + b[0], a[1] + b[1])

inf = 10000000000000000000
factor = len(rooms["T"][0][0])
hf = ((factor - 1) // 2)

positions = [ (hf, 0, 0), (factor, hf, 1), (hf, factor, 0), (0, hf, 1) ]

moves = (
	[
		((0, 1), 0, 0, 2, (0, 0)),
		((0, 0), 1, 0, 3, (0, 0)),
		((1, 0), 1, 0, 1, (0, 0)),
		((0, -1), 0, 2, 0, (0, -1)),
		((0, -1), 1, 2, 3, (0, -1)),
		((1, -1), 1, 2, 1, (0, -1)),
	],
	[
		((1, 0), 1, 3, 1, (0, 0)),
		((0, 0), 0, 3, 0, (0, 0)),
		((0, 1), 0, 3, 2, (0, 0)),
		((-1, 0), 1, 1, 3, (-1, 0)),
		((-1, 0), 0, 1, 0, (-1, 0)),
		((-1, 1), 0, 1, 2, (-1, 0)),
	]
)

def pathfind(icosts, initial):
	costs = {}
	hp = []
	seen = set()

	costs[initial] = 0
	hp.append((0, initial))

	while hp:
		_, v = heapq.heappop(hp)
		if v in seen:
			continue

		vx, vy, vs = v
		cost = costs[v]
		seen.add(v)

		for i, (move, mside, ms, me, mroom) in enumerate(moves[vs]):
			nb = add((vx, vy), move)
			nx, ny = nb
			nbf = (nx, ny, mside)
			if nx < 0 or ny < 0 or nx > factor or nx == factor and mside == 0 or ny > factor or ny == factor and mside == 1 or nbf in seen:
				continue

			rpos = add((vx, vy), mroom)
			step = icosts[rpos[1]][rpos[0]][ms][me]
			if step >= inf:
				continue

			next = cost + step
			prev = costs.get(nbf, None)
			if prev is None or next < prev:
				costs[nbf] = next
				heapq.heappush(hp, (next, nbf))
	return costs

def pathfindSides(icosts):
	res = [ [ 0 for x in range(4) ] for y in range(4) ]
	for start in range(4):
		costs = pathfind(icosts, positions[start])
		for end in range(0, start):
			cost = costs.get(positions[end], inf)
			res[end][start] = cost
			res[start][end] = cost
	return res

expansions = 9
table = [ {} for _ in range(expansions + 1) ]

def genMundaneIcosts(room):
	out = [ [ [ [ inf for _ in range(4) ] for _ in range(4) ] for y in range(factor) ] for x in range(factor) ]
	for y in range(factor):
		for x in range(factor):
			tile = room[y][x]
			if tile == ".":
				for ss in range(4):
					for se in range(4):
						out[y][x][ss][se] = 0 if ss == se else 1
	return out

def genRecursiveIcosts(room, depth):
	out = [ [ None for y in range(factor) ] for x in range(factor) ]
	for y in range(factor):
		for x in range(factor):
			out[y][x] = table[depth - 1][room[y][x]]
	return out

for i in range(expansions + 1):
	for room in rooms:
		if i == 0:
			icosts = genMundaneIcosts(rooms[room][1])
		else:
			icosts = genRecursiveIcosts(rooms[room][0], i)
		table[i][room] = pathfindSides(icosts)

print(table[expansions]["T"][3][1] - 1)
