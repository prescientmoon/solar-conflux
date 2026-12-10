import sys

grid = []
for i, line in enumerate(sys.stdin):
	row = []
	for c in line.strip():
		row.append(c)
	grid.append(row)

h = len(grid)
w = len(grid[0])

def get(grid, x, y):
	if x < 0 or y < 0 or x >= w or y >= h:
		return "#"
	return grid[y][x]
def setAt(grid, x, y, tile):
	grid[y][x] = tile
def clone(grid):
	return [ [ c for c in row ] for row in grid ]

# bits go T-R-B-L
connections = {
	"|": 0b1010,
	"-": 0b0101,
	"F": 0b0110,
	"7": 0b0011,
	"L": 0b1100,
	"J": 0b1001,
}

def connectsTo(tile, side):
	return connections[tile] & (1 << side)

def add(a, b):
	return (a[0] + b[0], a[1] + b[1])
def sub(a, b):
	return (a[0] - b[0], a[1] - b[1])

directions = [ (-1, 0), (0, 1), (1, 0), (0, -1) ]

def validAt(grid, tile, x, y):
	for side in range(4):
		opside = (side + 2) % 4
		pos = add(directions[side], (x, y))
		nb = get(grid, *pos)
		if connectsTo(tile, side):
			if nb == ".":
				continue
			elif nb == "#":
				return False
			elif not connectsTo(nb, opside):
				return False
			else:
				continue
		else:
			if nb in connections and connectsTo(nb, opside):
				return False
	return True

def simplifyOnce(grid):
	progress = False
	for y in range(h):
		for x in range(w):
			tile = get(grid, x, y)
			if tile != ".":
				continue
			good = []
			for possibility in connections.keys():
				if validAt(grid, possibility, x, y):
					good.append(possibility)
			if len(good) == 0:
				return False, False
			if len(good) == 1:
				grid[y][x] = good[0]
				progress = True
	return progress, True

def validBoard(grid):
	for y in range(h):
		for x in range(w):
			tile = get(grid, x, y)
			if tile in connections and not validAt(grid, tile, x, y):
				return False
	return True

def simplifyLoop(grid):
	while True:
		progress, valid = simplifyOnce(grid)
		if not valid or not validBoard(grid):
			return False
		elif not progress:
			return True

fancyChars = {
	"|": "┃",
	"-": "━",
	"F": "┏",
	"7": "┓",
	"L": "┗",
	"J": "┛",
	".": ".",
	"#": "╳",
}

def printGrid(grid):
	print("*" * w)
	for y in range(h):
		for x in range(w):
			print(fancyChars[get(grid, x, y)], end="")
		print()
	print("*" * w)

prices = {
	"|": 2,
	"-": 3,
	"F": 5,
	"7": 7,
	"L": 11,
	"J": 13,
}

def buildPrice(grid):
	total = 0
	for y in range(h):
		for x in range(w):
			tile = get(grid, x, y)
			if tile not in prices:
				continue
			total += prices[tile] * (1 + y + x * 1000)
	return total

def findCCs(grid):
	# Union find
	parents = [ [ (x, y) for x in range(w) ] for y in range(h) ]

	def findParent(x, y):
		p = parents[y][x]
		if p == (x, y):
			return p
		next = findParent(*p)
		parents[y][x] = next
		return next

	def mergeSets(a, b):
		pa = findParent(*a)
		pb = findParent(*b)
		parents[pb[1]][pb[0]] = pa

	for y in range(h):
		for x in range(w):
			tile = get(grid, x, y)

			if tile in connections:
				for side in range(4):
					other = add((x, y), directions[side])
					if connectsTo(tile, side):
						mergeSets((x, y), other)
			elif tile == ".":
				for possibility in connections.keys():
					if validAt(grid, possibility, x, y):
						for side in range(4):
							other = add((x, y), directions[side])
							if connectsTo(possibility, side):
								mergeSets((x, y), other)

	ccs = 0
	for y in range(h):
		for x in range(w):
			tile = get(grid, x, y)
			if tile == "#":
				continue
			if parents[y][x] == (x, y):
				ccs += 1

	return ccs

def countUnknowns(grid):
	total = 0
	for y in range(h):
		for x in range(w):
			if get(grid, x, y) == ".":
				total += 1
	return total

def findUnknown(grid):
	for y in range(h):
		for x in range(w):
			if get(grid, x, y) == ".":
				return (x, y)
	return None

leastUnknowns = countUnknowns(grid)

def search(grid):
	if not simplifyLoop(grid):
		return

	ccs = findCCs(grid)
	if ccs > 1:
		return

	global leastUnknowns
	unknowns = countUnknowns(grid)

	if leastUnknowns > unknowns:
		leastUnknowns = unknowns
		print(f"Found a board with only {unknowns} unknowns")
		if unknowns < 5:
			printGrid(grid)

	unknown = findUnknown(grid)
	if unknown is None:
		return grid

	good = []
	for possibility in connections.keys():
		if validAt(grid, possibility, *unknown):
			good.append(possibility)

	if len(good) == 0:
		return
	
	for possibility in good:
		new = clone(grid)
		setAt(new, *unknown, possibility)
		res = search(new)
		if res:
			return res

res = search(grid)
print(buildPrice(res))
