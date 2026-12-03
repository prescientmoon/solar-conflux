-- {{{ Hex helpers
function cubeToAxial(q, r, s)
	return q, r
end

function axialToCube(q, r)
	local s = -q - r
	return q, r, s
end

function cubeRound(hq, hr, hs)
	local q = round(hq)
	local r = round(hr)
	local s = round(hs)

	local q_diff = math.abs(hq - q)
	local r_diff = math.abs(hr - r)
	local s_diff = math.abs(hs - s)

	if q_diff > r_diff and q_diff > s_diff then
		q = -r-s
	elseif r_diff > s_diff then
		r = -q-s
	else
		s = -q-r
	end

	return q, r, s
end

function axialRound(q, r)
	return cubeToAxial(cubeRound(axialToCube(q, r)))
end

function axialToOffset(q, r)
	local parity = r % 2
	local col = q + (r - parity) / 2
	local row = r
	return col, row
end
-- }}}
