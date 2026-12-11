import sys
import heapq

commands = []

for i, line in enumerate(sys.stdin):
	words = line.strip().split(" ")
	assert words[0] == "acc"
	assert words[1] == "="
	if words[2] == "acc":
		assert words[3] == "+"
		term = int(words[4])
		op = "add"
	else:
		assert words[3] == "-"
		assert words[4] == "acc"
		term = int(words[2])
		op = "sub"
	
	if len(words) > 5:
		assert words[5] == "if"
		assert words[6] == "acc"
		assert words[7] == "<" or words[7] == ">"
		cond = words[7]
		condTerm = int(words[8])
	else:
		cond = "true"
		condTerm = None
	
	commands.append((op, term, cond, condTerm))

def satisfies(acc, cond, cterm):
	if cond == "<":
		return acc < cterm
	elif cond == ">":
		return acc > cterm
	elif cond == "true":
		return True
	elif cond == "false":
		return False

def exec(command, acc):
	op, term, cond, cterm = command
	if not satisfies(acc, cond, cterm):
		return acc
	elif op == "add":
		return acc + term
	elif op == "sub":
		return term - acc

def execMany(commands, acc):
	for command in commands:
		acc = exec(command, acc)
	return acc

print(execMany(commands, 2026))

def iseqValid(iseq):
	return len(iseq) % 2 == 0 and sorted(iseq) == iseq

def iseqOp(op, term, iseq):
	if op == "add":
		return [ acc - term for acc in iseq ]
	elif op == "sub":
		return [ term - acc + 1 for acc in iseq ][::-1]

def iseqSatisfies(iseq, cond, cterm):
	assert iseqValid(iseq)
	if cond == "true" or not iseq:
		return iseq
	elif cond == "false":
		return []
	elif cond == ">":
		lowerCount = len([ acc for acc in iseq if acc < cterm + 1 ])
		raw = [ acc for acc in iseq if acc > cterm ]
		assert len(raw) % 2 == lowerCount % 2
		if lowerCount % 2 == 1:
			if iseq[lowerCount] > cterm + 1:
				return [ cterm + 1 ] + raw
			else:
				return raw[1:]
		else:
			return raw
	elif cond == "<":
		upperCount = len([ acc for acc in iseq if acc > cterm - 1 ])
		raw = [ acc for acc in iseq if acc < cterm ]
		assert len(raw) % 2 == upperCount % 2
		if upperCount % 2 == 1:
			return raw + [ cterm ]
		else:
			return raw

def iseqNormalize(x):
	assert iseqValid(x)
	res = []
	i = 0
	while i < len(x):
		if i + 1 < len(x) and x[i] == x[i + 1]:
			i += 2
		else:
			res.append(x[i])
			i += 1
	assert iseqValid(res)
	return res

def iseqMerge(a, b):
	return iseqNormalize(list(heapq.merge(a, b)))

def invertCond(cond, cterm):
	if cond == "false":
		return "true", None
	if cond == "true":
		return "false", None
	elif cond == "<":
		return (">", cterm - 1)
	elif cond == ">":
		return ("<", cterm + 1)

def reverse(command, accs):
	assert iseqValid(accs)
	op, term, cond, cterm = command
	touched = iseqOp(op, term, accs)
	assert iseqValid(touched)
	touchedValid = iseqSatisfies(touched, cond, cterm)
	assert iseqValid(touchedValid)
	untouched = iseqSatisfies(accs, *invertCond(cond, cterm))
	assert iseqValid(untouched)
	return iseqMerge(touchedValid, untouched)

def reverseMany(command, acc):
	iseq = [ acc, acc + 1 ]
	for command in commands[::-1]:
		iseq = reverse(command, iseq)
	return iseq

def iseqCount(iseq):
	assert iseqValid(iseq)
	total = 0
	for i in range(len(iseq) // 2):
		a = iseq[2 * i + 0]
		b = iseq[2 * i + 1]
		total += b - a
	return total

print(iseqCount(reverseMany(commands, 2026)))
