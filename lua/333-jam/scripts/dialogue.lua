local builderTarget

local charSpeakSfx = {
	universe = love.audio.newSource("sfx/what_6a.wav", "static"),
	devil_scary = love.audio.newSource("sfx/growly_6a.wav", "static"),
	devil = love.audio.newSource("sfx/growly_6b.wav", "static")
}

local charSprites = {
	devil_scary = love.graphics.newImage("sprites/devil_angry.png"),
	devil_wow = love.graphics.newImage("sprites/devil_wow.png"),
	devil_smug = love.graphics.newImage("sprites/devil_smug.png"),
	devil = love.graphics.newImage("sprites/devil_blank.png")
}

local charPitchMults = {
	devil_wow = 1.15
}

local charAmpMults = {
	devil_wow = 2,
	devil_smug = 3
}

-- Dialogue builder fuckery
local function dbCharacter(character)
	table.insert(builderTarget, { type="character", data=character })
	table.insert(builderTarget, { type="pose", data=nil })
end

local function dbText(line)
	for w in line:gmatch("%S+") do
		table.insert(builderTarget, { type="word", data=w })
	end
	table.insert(builderTarget, { type="linebreak" })
end

local function dbNext()
	table.insert(builderTarget, { type="clear" })
end

local function dbPose(pose)
	table.insert(builderTarget, { type="pose", data=pose })
end

local function gameStartDialogue()
	builderTarget = {}
	dbCharacter("universe")
	dbText("Hi ^^!")
	dbText("You can use Z, Space, or mouse clicks to go to the next dialogue box.")
	dbNext()
	dbText("!!")
	dbText("The rest will be explained as you go.")
	dbText("I'll leave you to it!")

	dbNext()
	dbCharacter("devil")
	dbPose("scary")
	dbText("BE NOT AFRAID")
	dbNext()
	dbText("...")
	dbPose("wow")
	dbText("...")
	dbNext()
	dbPose("normal")
	dbText("Oh, it's you.")
	dbText("I've been awaiting your arrival.")
	dbNext()
	dbText("Must've really angered God for them to send all three of your sons in here, huh?")
	dbNext()
	dbText("What can you do, just God being God, I guess")
	dbPose("smug")
	dbText("...")
	dbNext()
	dbPose("normal")

	-- Explain map mechanics, then reveal the three mystery rooms, and let the
	-- player go :3
end

local dialogueBoxSprite = love.graphics.newImage("sprites/dialogue-box-light.png")

function dialogueInit()
	gameStartDialogue()
	-- temp
	scene = "dialogue"
end

local character
local pose
local function posedCharacter()
	if not pose then
		return character
	else
		return character .. "_" .. pose
	end
end

local currentWords = {}
local currentWord
local currentWordChars

local genericTimer
local genericTimerAmount
local genericTimerBop

local wx, wy
local iwx = 10
local iwy = 98

local function drawWord(fullword, word)
	if fullword == "\n" then
		wx = iwx
		wy = wy + mainFontSize + 2
		return
	end

	local w = mainFont:getWidth(fullword)
	if wx + w >= 233 then
		wx = iwx
		wy = wy + mainFontSize - 5
	end
	love.graphics.print(word, wx, wy)
	wx = wx + w + 5
end

function dialogueDraw()
	if scene ~= "dialogue" then return end

	noink()
	love.graphics.draw(
		dialogueBoxSprite, 0,
		gameHeight - dialogueBoxSprite:getHeight()
	)

	ink(0)
	wx, wy = iwx, iwy
	for _, word in ipairs(currentWords) do
		drawWord(word, word)
	end
	if currentWord and currentWordChars then
		drawWord(currentWord, currentWord:sub(1, 1 + currentWordChars))
	end

	if character then
		local sprite = charSprites[posedCharacter()]
		if not sprite then sprite = charSprites[character] end
		if not sprite then goto character_end end

		local sp = 20

		local bop = 0
		if genericTimer ~= nil and genericTimerBop then
			local diff = tick.frame - genericTimer
			local t = clamp(0, 1, remap(diff, 0, genericTimerAmount / 2, 0, 1))
			local t2 = 1 - (2 * t - 1)^2
			local max = remap(genericTimerAmount, 3, 20, 2, 10)
			bop = round(remap(t2, 0, 1, 0, max))
		end

		noink()
		love.graphics.draw(
			sprite, sp,
			gameHeight - dialogueBoxSprite:getHeight() - sprite:getHeight() - sp/2 - bop
		)

		::character_end::
	end
end

local function sayChar(skipMode)
	if not skipMode then
		local sfx = charSpeakSfx[posedCharacter()]
		if not sfx then sfx = charSpeakSfx[character] end
		local cloned = sfx:clone()
		local pitchMult = charPitchMults[posedCharacter()]
		if not pitchMult then pitchMult = 1 end
		local ampMult = charAmpMults[posedCharacter()]
		if not ampMult then ampMult = 1 end
		cloned:setPitch(pitchMult * 1.01 ^ (ampMult * math.random(-10, 10)))
		cloned:play()
	end

	local ix = currentWordChars + 1
	local char = currentWord:sub(ix, ix)
	local amount = 3
	if char == "^" or char == "." or char == "!" or char == "?" then
		amount = 20
	elseif char == "," then
		amount = 10
	end
	genericTimer = tick.frame
	genericTimerAmount = amount
	genericTimerBop = true
end

local function shouldSkip()
	return lmbPressed() or consumeEvent("space")
end

function dialogueUpdate()
	if scene ~= "dialogue" then return end
	local skipMode = false
	while true do
		if genericTimer then
			local diff = tick.frame - genericTimer
			if not skipMode and diff < genericTimerAmount then
				if shouldSkip() then
					skipMode = true
				else
					return
				end
			end
			genericTimer = nil
		end

		if currentWord then
			currentWordChars = currentWordChars + 1
			if currentWordChars >= #currentWord then
				table.insert(currentWords, currentWord)
				currentWord = nil
				genericTimer = tick.frame
				genericTimerAmount = 2
				genericTimerBop = false
			else
				sayChar(skipMode)
			end
			goto continue
		end

		if not builderTarget or not #builderTarget then return end
		local head = builderTarget[1]

		if head.type == "character" then
			character = head.data
		elseif head.type == "pose" then
			pose = head.data
		elseif head.type == "linebreak" then
			table.insert(currentWords, "\n")
			genericTimer = tick.frame
			genericTimerAmount = 20
			genericTimerBop = false
		elseif head.type == "clear" then
			if not shouldSkip() then return end
			currentWords = {}
		elseif head.type == "word" then
			currentWord = head.data
			currentWordChars = 0
			sayChar(skipMode)
		end

		if #builderTarget == 1 then
			builderTarget = nil
		else
			table.remove(builderTarget, 1)
		end

		::continue::
	end
end
