local builderTarget

-- {{{ Resources
local charSpeakSfx = {
	universe = love.audio.newSource("sfx/what_6a.wav", "static"),
	devil_scary = love.audio.newSource("sfx/growly_6a.wav", "static"),
	devil = love.audio.newSource("sfx/growly_6b.wav", "static")
}

local charSprites = {
	devil_scary = love.graphics.newImage("sprites/devil_angry.png"),
	devil_wow = love.graphics.newImage("sprites/devil_wow.png"),
	devil_smug = love.graphics.newImage("sprites/devil_smug.png"),
	devil_laughing = love.graphics.newImage("sprites/devil_laugh.png"),
	devil_huh = love.graphics.newImage("sprites/devil_huh.png"),
	devil = love.graphics.newImage("sprites/devil_blank.png")
}

local charPitchMults = {
	devil_wow = 1.15,
	devil_huh = 0.75,
	devil_laughing = 0.85,
	devil_smug = 1.05
}

local charAmpMults = {
	devil_wow = 2,
	devil_huh = 2,
	devil_smug = 1.5,
	devil_laughing = 1.3
}

local diagrams = {
	cave_hexagons = love.graphics.newImage("sprites/diagram-cave-hexagons.png"),
	cave_bombs = love.graphics.newImage("sprites/diagram-cave-bombs.png"),
	cave_numerals = love.graphics.newImage("sprites/diagram-cave-numerals.png")
}

-- Dialogue builder fuckery
local function dbCharacter(character)
	table.insert(builderTarget, { type="character", data=character })
	table.insert(builderTarget, { type="pose", data=nil })
end

local function dbDiagram(sprite)
	table.insert(builderTarget, { type="diagram", data=sprite })
end

local function dbText(line)
	for w in line:gmatch("%S+") do
		table.insert(builderTarget, { type="word", data=w })
	end
	table.insert(builderTarget, { type="linebreak" })
end

local function dbClear()
	table.insert(builderTarget, { type="clear" })
end

local function dbNext()
	table.insert(builderTarget, { type="hold" })
	table.insert(builderTarget, { type="clear" })
end

local function dbPose(pose)
	table.insert(builderTarget, { type="pose", data=pose })
end

local function dbMap()
	table.insert(builderTarget, { type="map" })
end
-- }}}
-- {{{ Game start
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
	dbText("Okie, so here's the deal.")
	dbPose("laughing")
	dbText("I can't just let your sons go, given that I'm, the devil and all.")

	dbNext()
	dbPose("wow")
	dbText("Let us settle this with a game!!!")

	dbNext()
	dbPose("normal")
	dbText("I will let you roam free through the caves your sons lie in.")

	dbNext()
	dbPose("normal")
	dbText("Find your sons & make it out alive, and I will look the other way.")

	dbNext()
	dbPose("smug")
	dbText("In case you are to die in my domain, I will let my cat feed on your remains.")
	dbPose("laughing")
	dbText("Sounds only fair!")

	dbNext()
	dbText("What do you say?")

	dbNext()
	dbPose("wow")
	dbText("Excellent!")

	dbNext()
	dbPose("normal")
	dbDiagram(diagrams.cave_hexagons)
	dbText("My caves are divided in rooms with 6 sides each.")
	dbPose("smug")
	dbText("(that is indeed my favourite digit, how could you tell?)")

	dbNext()
	dbPose("normal")
	dbText("You are free to check out any of the rooms.")
	dbDiagram(diagrams.cave_bombs)
	dbPose("scary")
	dbText("But beware, for some will trap your soul for eternity.")

	dbNext()
	dbDiagram(nil)
	dbPose("normal")
	dbText("But worry not! There's no gambling involved.")
	dbPose("smug")
	dbText("I might be evil, but I'm not EVIL.")

	dbNext()
	dbPose("normal")
	dbText("I have designed these caverns such that you can make it out without leaving anything to chance!")

	dbNext()
	dbDiagram(diagrams.cave_numerals)
	dbText("Once explored, a room will reveal the number of traps among its direct neighbours.")

	dbNext()
	dbPose("laughing")
	dbText("It's kind of like the hit game \"Minesweeper\" ^^")

	dbNext()
	dbPose("huh")
	dbDiagram(nil)
	dbText("Huh, you want to know what is inside the rooms themselves?")
	dbText("...")

	dbNext()
	dbPose("smug")
	dbText(":3")
	dbPose("laughing")
	dbText("...")
	dbText(":3 :3 :3")

	dbNext()
	dbPose("normal")
	dbText("I have marked three starting rooms as safe on your map!")
	dbText("(...watching you die right away would be no fun)")

	dbNext()
	dbText("I'll leave you to it!")
	dbMap()

	-- Explain map mechanics, then reveal the three mystery rooms, and let the
	-- player go :3
end
-- }}}
-- {{{ Two roomrs
function twoRoomDialogue(i)
	builderTarget = {}
	dbCharacter("devil")
	dbPose("normal")
	if i == 0 then
		dbText("Waow, we meet again! That was quick...")

		dbNext()
		dbPose("wow")
		dbText("Did you know you can flag dangerous rooms on your map?")
		dbPose("huh")
		dbText("...oh, you did?")

		dbNext()
		dbText("...")
		dbPose("normal")
		dbText("I'll leave you to it then!")
		dbMap()
	elseif i == 1 then
		dbText("Second one of these!")
		dbText("This reminds me...")

		dbNext()
		dbPose("wow")
		dbText("No row of my caverns contains more than two rooms of the same kind!")

		dbNext()
		dbPose("normal")
		dbText("That's kind of important...")
		dbPose("smug")
		dbText("Make of that what you will!")
		dbText("...")
		dbMap()
	end
end
-- }}}

local dialogueBoxSprite = love.graphics.newImage("sprites/dialogue-box-light.png")

function dialogueInit()
	gameStartDialogue()
	-- twoRoomDialogue(1)
	-- temp
	scene = "map"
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
local diagram

local genericTimer
local genericTimerAmount
local genericTimerBop

local wx, wy
local iwx = 10
local iwy = 98
local wh

local function drawWord(fullword, word)
	if fullword == "\n" then
		wx = iwx
		wy = wy + mainFontSize + 2
		return
	end

	local w = math.ceil(mainFont:getWidth(fullword))
	if wx + w >= 233 then
		wx = iwx
		wy = wy + mainFontSize - 5
	end
	if word then
		love.graphics.print(word, wx, wy)
	end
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
	wx, wy = iwx, iwy + (75 - (wh or 0)) / 2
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

	if diagram then
		local sp = 20
		noink()
		love.graphics.draw(
			diagram,
			gameWidth - diagram:getWidth() - sp,
			gameHeight - dialogueBoxSprite:getHeight() - diagram:getHeight() - sp/2
		)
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
	if char == "^" or char == "." or char == "!" or char == "?" or char == "\"" then
		amount = 20
	elseif char == "," then
		amount = 10
	end
	genericTimer = tick.frame
	genericTimerAmount = amount
	genericTimerBop = true
end

local function shouldSkip()
	return consumeEvent("lmb") or consumeEvent("space")
end

local function computeTextHeight()
	wx, wy = iwx, iwy
	for _, head in ipairs(builderTarget) do
		if head.type == "clear" then
			break
		elseif head.type == "linebreak" then
			drawWord("\n", nil)
		elseif head.type == "word" then
			drawWord(head.data, nil)
		end
	end

	return wy - iwy
end

local function shouldWeActuallyWaitThough()
	if currentWord and currentWordChars < #currentWord then
		return true
	end

	for _, head in ipairs(builderTarget) do
		if head.type == "clear" then
			break
		elseif head.type == "map" then
			break
		elseif head.type == "word" then
			return true
		end
	end

	return false
end

local function clearText()
	currentWords = {}
	wh = nil
end

function dialogueUpdate()
	if transitioning() or scene ~= "dialogue" then return end
	local skipMode = false
	while true do
		if genericTimer then
			local diff = tick.frame - genericTimer
			if not skipMode and diff < genericTimerAmount then
				if shouldSkip() or not shouldWeActuallyWaitThough() then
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

		if wh == nil then
			wh = computeTextHeight()
		end

		if head.type == "character" then
			character = head.data
		elseif head.type == "pose" then
			pose = head.data
		elseif head.type == "diagram" then
			diagram = head.data
		elseif head.type == "linebreak" then
			table.insert(currentWords, "\n")
			genericTimer = tick.frame
			genericTimerAmount = 20
			genericTimerBop = false
		elseif head.type == "clear" then
			clearText()
		elseif head.type == "hold" then
			if not shouldSkip() then return end
		elseif head.type == "word" then
			currentWord = head.data
			currentWordChars = 0
			sayChar(skipMode)
		elseif head.type == "map" then
			mapEnter(clearText)
			return
		end

		if #builderTarget == 1 then
			builderTarget = nil
		else
			table.remove(builderTarget, 1)
		end

		::continue::
	end
end
