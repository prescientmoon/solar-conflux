import sys
import math
import heapq

zones = []
grid, robots, shelters = [], [], []

def endZone():
	global grid, robots, shelters
	zones.append((grid, robots, shelters))
	grid, robots, shelters = [], [], []

for i, line in enumerate(sys.stdin):
	if line.strip() == "":
		endZone()
		continue

	row = []
	for c in line.strip():
		pos = (len(row), len(grid))
		if c == "@":
			robots.append(pos)
			row.append(".")
		elif c == "S":
			shelters.append(pos)
			row.append(".")
		else:
			row.append(c)
	grid.append(row)

endZone()

def add(a, b):
	return (a[0] + b[0], a[1] + b[1])
def sub(a, b):
	return (a[0] - b[0], a[1] - b[1])

inf = 100000000000000000
def pathfind(grid, initial, obstacles):
	w, h = len(grid[0]), len(grid)

	costs = [ [ inf for x in range(w) ] for y in range(h) ]
	hp = [(0, initial, ())]
	seen = set()
	costs[initial[1]][initial[0]] = 0

	while hp:
		cost, vx, path = heapq.heappop(hp)
		if vx in seen:
			continue

		seen.add(vx)

		for dx in range(-1, 2):
			for dy in range(-1, 2):
				if dy == 0 and dx == 0 or dx * dy != 0:
					continue
				nb = add(vx, (dx, dy))
				nx, ny = nb
				if nx < 0 or ny < 0 or nx >= w or ny >= h:
					continue
				tile = grid[ny][nx]
				if tile != "." or nb in obstacles or nb in seen:
					continue
				prev = costs[ny][nx]
				next = cost + 1
				if next < prev:
					costs[ny][nx] = next
					heapq.heappush(hp, (next, nb, (vx, path)))

	return costs

def go(grid, robots, shelters, obstacles=set()):
	if len(robots) == 0:
		return 0

	smallest = None
	for robot in robots:
		otherRobots = robots - set([ robot ])
		costs = pathfind(grid, robot, obstacles.union(otherRobots))
		for shelter in shelters:
			sx, sy = shelter
			if costs[sy][sx] >= inf:
				continue
			otherShelters = shelters - set([ shelter ])
			newObstacles = obstacles.union(set([ robot, shelter ]))
			deeper = go(grid, otherRobots, otherShelters, newObstacles)
			if deeper is None:
				continue
			maybe = deeper + costs[sy][sx]
			if smallest is None or maybe < smallest:
				smallest = maybe
		break
	return smallest

prod = 1
for grid, robots, shelters in zones:
	cheapest = go(grid, set(robots), set(shelters))
	prod *= cheapest
print(prod)

def loclist(robots):
	return ";".join([ f"{x},{y}" for x,y in robots ])

directions = [ (-1, 0), (0, 1), (1, 0), (0, -1) ]

def applyMove(grid, robots, side):
	w, h = len(grid[0]), len(grid)
	d = directions[side]
	res = []
	for r in robots:
		nb = add(r, d)
		nx, ny = nb
		if nx < 0 or ny < 0 or nx >= w or ny >= h or grid[ny][nx] != ".":
			res.append(r)
		else:
			res.append(nb)
	return res

def pathfindMany(grid, initial, shelters):
	w, h = len(grid[0]), len(grid)

	shelterCosts = []
	for shelter in shelters:
		shelterCosts.append(pathfind(grid, shelter, set()))
	shelterIndices = []
	for robot in initial:
		md = None
		mdi = None
		for i in range(len(shelters)):
			cost = shelterCosts[i][robot[1]][robot[0]]
			if md is None or cost < md and cost < inf:
				md = cost
				mdi = i
		assert md is not None
		shelterIndices.append(mdi)

	def heuristic(robots):
		total1 = None
		for i, (rx, ry) in enumerate(robots):
			piece = shelterCosts[shelterIndices[i]][ry][rx]
			if total1 is None or piece > total1:
				total1 = piece
		return total1

	assert heuristic(shelters) == 0

	def setCost(at, known, hash=None):
		if hash is None:
			hash = loclist(at)
		hcost = known + heuristic(at)
		costs[hash] = known
		hcosts[hash] = hcost
		return hcost
	
	costs = {}
	hcosts = {}
	
	hp = [(setCost(initial, 0), initial)]
	seen = set()

	i = 0
	while hp:
		i += 1
		_, robots = heapq.heappop(hp)

		hash = loclist(robots)
		if hash in seen:
			continue
		seen.add(hash)

		cost = costs[hash]
		if not len(set(robots) - set(shelters)):
			return cost

		for side in range(4):
			new = applyMove(grid, robots, side)
			nhash = loclist(new)
			if nhash == hash:
				continue
			prev = costs.get(nhash, None)
			next = cost + 1
			if prev is None or next < prev:
				heapq.heappush(hp, (setCost(new, next, nhash), new))
				if nhash in seen:
					seen.remove(nhash)

prod = 1
for i, (grid, robots, shelters) in enumerate(zones):
	cheapest = pathfindMany(grid, robots, shelters)
	print(cheapest)
	prod *= cheapest
print(prod)
