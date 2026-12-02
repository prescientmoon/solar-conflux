template = [
	["W", "W", ".", ".", ".", "."],
		["W", ".", ".", "3", "3", "."],
	["W", ".", "3", ".", ".", "3", "."],
		["W", ".", ".", "3", "3", "."],
	["W", ".", "3", ".", ".", "3", "."],
		["W", ".", ".", "3", "3", "."],
	["W", "W", ".", ".", ".", "."],
]

def show(puzzle):
	for i in range(len(puzzle)):
		if i % 2 == 0:
			for c in puzzle[i]:
				print(f"{c} ", end="")
			print("")
		else:
			for c in puzzle[i]:
				print(f" {c}", end="")
			print("")

def copy(puzzle):
	return list(list(row) for row in puzzle)

def get(puzzle, x, y):
	if x < 0 or y < 0 or y >= len(puzzle) or x >= len(puzzle[y]):
		return "E"
	return puzzle[y][x]

def neighbours(puzzle, x, y):
	res = []
	res.append((x - 1, y, get(puzzle, x - 1, y)))
	res.append((x + 1, y, get(puzzle, x + 1, y)))
	if y % 2 == 0:
		res.append((x - 1, y - 1, get(puzzle, x - 1, y - 1)))
		res.append((x - 1, y + 1, get(puzzle, x - 1, y + 1)))
		res.append((x, y - 1, get(puzzle, x, y - 1)))
		res.append((x, y + 1, get(puzzle, x, y + 1)))
	else:
		res.append((x, y - 1, get(puzzle, x, y - 1)))
		res.append((x, y + 1, get(puzzle, x, y + 1)))
		res.append((x + 1, y - 1, get(puzzle, x + 1, y - 1)))
		res.append((x + 1, y + 1, get(puzzle, x + 1, y + 1)))
	return list(c for c in res if c[2] != "E")

def valid(puzzle):
	for y in range(len(puzzle)):
		for x in range(len(puzzle[y])):
			c = get(puzzle, x, y)
			if c == "E":
				continue
			ns = neighbours(puzzle, x, y)
			bombs = len(list(c for n in ns if n[2] == "B"))
			empty = len(list(c for n in ns if n[2] == "."))
			if c == "3":
				if bombs > 3 or bombs + empty < 3:
					return False
			elif c == "1":
				if bombs > 1 or bombs + empty < 1:
					return False
	return True

def step(puzzle):
	changed = False
	for y in range(len(puzzle)):
		for x in range(len(puzzle[y])):
			c = get(puzzle, x, y)
			if c == "E":
				continue
			ns = neighbours(puzzle, x, y)
			bombs = len(list(n for n in ns if n[2] == "B"))
			empty = list(n for n in ns if n[2] == ".")
			if c == "3":
				if empty and len(empty) + bombs == 3:
					for ex, ey, _ in empty:
						puzzle[ey][ex] = "B"
					changed = True
			elif c == "1":
				if empty and len(empty) + bombs == 1:
					for ex, ey, _ in empty:
						puzzle[ey][ex] = "B"
					changed = True
	return changed

def simplify(puzzle):
	while True:
		changed = step(puzzle)
		if not changed:
			return True
		elif not valid(puzzle):
			return False

simplify(template)
show(template)

def count(puzzle, c):
	total = 0
	for y in range(len(puzzle)):
		for x in range(len(puzzle[y])):
			if puzzle[y][x] == c:
				total += 1
	return total

complete = []
minw = 100
def gen(puzzle, d = 0):
	global minw, complete
	empty = count(puzzle, ".")
	if not empty:
		walls = count(puzzle, "W")
		if walls == minw:
			complete.append(puzzle)
		elif walls < minw:
			complete = [puzzle]
			minw = walls
			print(minw)
			show(puzzle)
		return

	for y in range(len(puzzle)):
		for x in range(len(puzzle[y])):
			if puzzle[y][x] == ".":
				for option in ["1", "B", "W"]:
					c = copy(puzzle)
					c[y][x] = option
					if not valid(c):
						continue
					if not simplify(c):
						continue
					gen(c, d + 1)
				return
simplify(template)
gen(template)
print(len(complete))
print("ALL")
for i in range(len(complete)):
	print(i)
	show(complete[i])

