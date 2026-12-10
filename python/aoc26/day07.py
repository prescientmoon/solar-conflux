import numpy as np
import sys

def parseVec(word):
	x, y = word.split(",")
	return int(x), int(y)

labels = set()
lines = []
for line in sys.stdin:
	label, *words = line.strip().split(" ")
	assert words[0] == "is"
	labels.add(label)
	if words[1] == "at":
		lines.append((label, "set", parseVec(words[2])))
	elif words[1] == "between":
		assert words[3] == "and"
		lines.append((label, "average", words[2], words[4]))
		labels.add(words[2])
		labels.add(words[4])
	else:
		assert words[2] == "from"
		lines.append((label, "delta", parseVec(words[1]), words[3]))
		labels.add(words[3])

count = len(labels)
size = max(2 * len(lines), count)
m = np.zeros((2 * len(lines), 2 * count), dtype=np.double)
v = np.zeros(2 * len(lines), dtype=np.double)

indices = dict()
def getId(label):
	if label not in indices:
		indices[label] = len(indices)
	return indices[label]

for i, (label, kind, *rest) in enumerate(lines):
	id = getId(label)
	if kind == "set":
		m[2 * i + 0, 2 * id + 0] = 1
		m[2 * i + 1, 2 * id + 1] = 1
		v[2 * i + 0] = rest[0][0]
		v[2 * i + 1] = rest[0][1]
	elif kind == "delta":
		other = getId(rest[1])
		m[2 * i + 0, 2 * id + 0] = 1
		m[2 * i + 1, 2 * id + 1] = 1
		m[2 * i + 0, 2 * other + 0] = -1
		m[2 * i + 1, 2 * other + 1] = -1
		v[2 * i + 0] = rest[0][0]
		v[2 * i + 1] = rest[0][1]
	elif kind == "average":
		one = getId(rest[0])
		two = getId(rest[1])
		m[2 * i + 0, 2 * id + 0] = 1
		m[2 * i + 1, 2 * id + 1] = 1
		m[2 * i + 0, 2 * one + 0] = -0.5
		m[2 * i + 1, 2 * one + 1] = -0.5
		m[2 * i + 0, 2 * two + 0] = -0.5
		m[2 * i + 1, 2 * two + 1] = -0.5

solution, *_ = np.linalg.lstsq(m, v)
print(solution.shape, m.shape, v.shape)

def find(label):
	id = getId(label)
	return solution[2 * id + 0], solution[2 * id + 1]

print(find("SHOVEL"))
print(find("X"))
