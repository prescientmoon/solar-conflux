import sys

for i, line in enumerate(sys.stdin):
	rest = line.split(":")[1].strip()
	assert i < 3
	if i == 0:
		seed = rest
	elif i == 1:
		start = int(rest)
	elif i == 2:
		length = int(rest)

# start +=  -1
start += 100000000000000 - 1

# b(0) = len(seed)
# b(k + 1) = b(k) + k + 1
# in other words, b(n) = len(seed) + n(n+1)/2
# a(k, i) =
#   if i < b(k - 1), then a(k - 1, i)
#   otherwise, a(k - 1, 2(k - 2) - (i - b(k - 1)))

bounds = [len(seed)]

while start + length > bounds[-1]:
	bounds.append(bounds[-1] + len(bounds))

def seq(i):
	for step, bound in enumerate(bounds):
		if i < bound:
			while step > 0:
				if i < bounds[step - 1]:
					# It would likely be faster to not spin here (and to instead jump to
					# a lower bound directly), but I'm lazy :p
					step -= 1
					continue
				assert i < bounds[step]
				i = 2 * (step - 1) - (i - bounds[step - 1])
				step -= 1
			return seed[i]
	raise Exception(f"WHAAAAT, {i} > {bounds[-1]}")

res = ""
for i in range(start, start+length):
	res = res + seq(i)
print(res)
