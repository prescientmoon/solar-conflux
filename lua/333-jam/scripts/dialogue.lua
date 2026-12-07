local builderTarget

-- {{{ Resources
local uniSfx = love.audio.newSource("sfx/what_6a.wav", "static")
local charSpeakSfx = {
	universe = uniSfx,
	son1 = uniSfx,
	son2 = uniSfx,
	son3 = uniSfx,
	devil_scary = love.audio.newSource("sfx/growly_6a.wav", "static"),
	devil = love.audio.newSource("sfx/growly_6b.wav", "static")
}

local charSprites = {
	devil_scary = love.graphics.newImage("sprites/devil_angry.png"),
	devil_wow = love.graphics.newImage("sprites/devil_wow.png"),
	devil_smug = love.graphics.newImage("sprites/devil_smug.png"),
	devil_laughing = love.graphics.newImage("sprites/devil_laugh.png"),
	devil_huh = love.graphics.newImage("sprites/devil_huh.png"),
	devil_stare = love.graphics.newImage("sprites/devil_stare.png"),
	devil = love.graphics.newImage("sprites/devil_blank.png"),
	son1 = love.graphics.newImage("sprites/son1.png"),
	son2 = love.graphics.newImage("sprites/son2.png"),
	son3 = love.graphics.newImage("sprites/son3.png"),
	universe = love.graphics.newImage("sprites/moon.png"),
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

local nobop = {
	son1 = true,
	son2 = true,
	son3 = true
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

local function dbHold()
	table.insert(builderTarget, { type="hold" })
end

local function dbNext()
	dbHold()
	dbClear()
end

local function dbPose(pose)
	table.insert(builderTarget, { type="pose", data=pose })
end

local function dbCallback(cb)
	table.insert(builderTarget, { type="callback", data = cb })
end

local function dbMap()
	dbCallback(function()
		mapEnter(function()
			background = 0
			clearText()
		end)
	end)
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
-- {{{ Death
function deathDialogue()
	builderTarget = {}
	dbCharacter("devil")
	dbText("You had one job, and you fucked it up...")
	dbText("...")
	dbNext()
	dbPose("scary")
	dbText("DIE!!!!!!!!!")
	dbNext()

	dbCharacter("universe")
	dbText("Hi there ^^")
	dbText("The perma death thingy is pretty bullshit, isn't it?")
	dbNext()
	dbText("On one hand, losing progress feels bad...")
	dbNext()
	dbText("On the other, any other way of making a meta puzzle around minesweeper mechanics would be prone to brute forcing.")
	dbNext()
	dbText("I had much grander plans for this ending, but I run out of time. Oops D:")
	dbNext()
	dbText("Bye ^^")
	dbCallback(function() love.event.quit(0) end)
end
-- }}}
-- {{{ Two rooms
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
	elseif i == 2 then
		dbText("Third of the twos :O")
		dbText("Threes are kind of important around these places, as you'll soon start to realise.")
		dbNext()
		dbText("It turns out the number of \"three\" rooms on any given row of these caves must be even!")
		dbNext()
		dbPose("smug")
		dbText("I hope you're taking notes!")
		dbText("...")
		dbText("...")
		dbHold()
		dbMap()
	elseif i == 3 then
		dbPose("smug")
		dbText("You might be wondering why I'm even putting you through this whole ordeal.")
		dbNext()
		dbPose("normal")
		dbText("You are not the first soul God has cursed into such an adventure. You are also not the last.")
		dbNext()
		dbPose("stare")
		dbText("I could just give you what you want, let you go, and yet...")
		dbText("...")
		dbNext()
		dbText("...here I am, carefully carving out the insides of mountains, arranging rooms in peculiar patterns...")
		dbNext()
		dbPose("huh")
		dbText("To what end?")
		dbText("Surely the souls of your sons are not worth risking over such matters?")
		dbNext()
		dbPose("normal")
		dbText("Odd as it might be though, I cannot find it in me to care about such things...")
		dbNext()
		dbPose("huh")
		dbText("Perhaps I would, were I to spend more time on it...")
		dbText("But time is running low...")
		dbNext()
		dbPose("scary")
		dbText("Go now...")
		dbMap()
	elseif i == 4 then
		dbPose("normal")
		dbText("When's the last time you gazed at the moon?")
		dbPose("smug")
		dbText("It's a beatiful thing!")
		dbNext()
		dbPose("stare")
		dbText("I often get caught in vicious cycles of not working on the things I'm supposed to be working on...")
		dbNext()
		dbText("Noticing the moon's out during the daytime is one thing that sometimes pulls me out of such cycles, if only for just a moment ~")
		dbHold()
		dbMap()
	elseif i == 5 then
		dbPose("stare")
		dbText("You do not technically need to know this to solve my puzzles, but...")
		dbNext()
		dbPose("wow")
		dbText("Have you noticed that no row of these caverns is duplicate-free? That is, they each contain at least one kind of room twice.")
		dbNext()
		dbPose("smug")
		dbText("For most of them, it follows by what they call the \"Pigeonhole Principle\"!")
		dbNext()
		dbPose("laughing")
		dbText("For the top and bottom rows, it follows by the map's geometry.")
		dbNext()
		dbPose("wow")
		dbText("The more you know!")
		dbHold()
		dbMap()
	elseif i == 6 then
		dbPose("smug")
		dbText("You might've caught onto this by now, but my cat is indeed one and the same with these caves.")
		dbNext()
		dbPose("huh")
		dbText("Don't ask how that works...")
		dbHold()
		dbMap()
	elseif i == 7 then
		dbPose("huh")
		dbText("\"No matter how great or small your accomplishments, to take time to think about a difficult problem is a beautiful thing.\"")
		dbNext()
		dbPose("normal")
		dbText("Just wanted to share a quote I recently came across and liked!")
		dbNext()
		dbPose("stare")
		dbText("While in the grand scheme of things, our little adventure matters not...")
		dbNext()
		dbText("And while these minesweeper-style puzzles are not particularly difficult...")
		dbNext()
		dbText("I must say...")
		dbText("Designing them all under time pressure (from God, of course) was quite fun!")
		dbHold()
		dbMap()
	elseif i == 8 then
		dbPose("stare")
		dbText("We're out of time")
		dbNext()
		dbText("AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA")
		dbMap()
	end
end

function preCreditsDialogue()
	builderTarget = {}
	dbCharacter("devil")
	dbPose("normal")
		dbPose("stare")
		dbText("I guess this is it, huh?")
		dbText("You did well!")
		dbNext()
		dbPose("huh")
		dbText("Umm, not sure what else there is to say...")
		dbText("... ... ...")
		dbNext()
		dbPose("wow")
		dbText("Worry not, for your sons are safe too!")
		dbNext()
		dbPose("smug")
		dbText("Don't ask me how I know :3")
		dbHold()
		dbCallback(function()
			transStart(2, 3, "in", function()
				clearText()
				credits()
			end, nil, { 1, 0, 2, 0, 1, 2, 0, 2, 1, 2, 0, 1, 2, 0, 1, 0 }, 5)
		end)
end
-- }}}
-- {{{ One room
function oneRoomDialogue(i)
	builderTarget = {}
	background = 0
	if i == 0 then
		dbCharacter("son1")
		dbText("In front of you lies your first born son!!!")
		dbNext()
		dbText("He seems... frozen?")
		dbText("You touch his face and...")
	elseif i == 1 then
		dbCharacter("son2")
		dbText("Another one of your sons!")
		dbText("This time you decide to be a bit more careful.")
		dbNext()
		dbText("You wrap your scarf around your hand before touching the boy only for...")
	elseif i == 2 then
		dbCharacter("son3")
		dbText("Third time's the charm, they say...")
		dbNext()
		dbText("Is the devil tricking you?") 
		dbText("Is freeing your children's souls even a possibility?")
		dbNext()
		dbText("It seems like every time you encounter one, the walls around you shift until you suddenly find yourself in...")
	end
	dbMap()
end
-- }}}
-- {{{ Credits
function credits(i)
	builderTarget = {}
	dbCharacter("universe")
	dbText("Hi! I hope you had as much fun playing this as we had making it!")
	dbNext()
	dbText("I've been very busy with university, so I could only spend one of the jam's three days working on this...")
	dbNext()
	dbText("Still, what started as a joke \"Let's make a quick & silly anti-game about 3-filled minesweeper boards\"...")
	dbNext()
	dbText("...somehow turned into the jam game I'm the most proud of???")
	dbNext()
	dbText("Sowwy, sowwy...")
	dbText("I'll stop with the yapping...")
	dbNext()
	dbText("This game was made by the following people:")
	dbNext()
	dbText("prescientmoon: programming, puzzle design, dialogue, icon / map art;")
	dbNext()
	dbText("Moonberry: character art, story & lore, talking me out of some silly ideas;")
	dbNext()
	dbText("Apple girlington: music;")
	dbNext()
	dbText("frogbox: play testing!")
	dbNext()
	dbText("you: playing <3")
	dbNext()
	dbCallback(function() love.event.quit(0) end)
	-- TODO
end
-- }}}
-- {{{ Implementation idk
local dialogueBoxSprite = love.graphics.newImage("sprites/dialogue-box-light.png")

function dialogueInit()
	gameStartDialogue()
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
local diagram

local genericTimer
local genericTimerAmount
local genericTimerBop

local wx, wy
local iwx = 10
local wh

local function iwy()
	if mainFontIndex % #mainFonts == 0 then
		return 98
	elseif mainFontIndex % #mainFonts == 1 then
		return 103
	elseif mainFontIndex % #mainFonts == 2 then
		return 103
	elseif mainFontIndex % #mainFonts == 3 then
		return 103
	end
end

local function lineSpacing()
	if mainFontIndex % #mainFonts == 0 then
		return 14
	elseif mainFontIndex % #mainFonts == 1 then
		return 12
	elseif mainFontIndex % #mainFonts == 2 then
		return 15
	elseif mainFontIndex % #mainFonts == 3 then
		return 11
	end
end

local function drawWord(fullword, word)
	local dy = 0
	if fullword == "\n" then
		wx = iwx
		wy = wy + lineSpacing() + 7
		return
	elseif fullword == "~" then
		wx = wx - 5
		dy = 8
	end

	local w = math.ceil(getFont():getWidth(fullword))
	if wx + w >= 233 then
		wx = iwx
		wy = wy + lineSpacing()
	end
	if word then
		love.graphics.print(word, wx, wy + dy)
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
	wx, wy = iwx, iwy() + (75 - (wh or 0)) / 2
	for _, word in ipairs(currentWords) do
		drawWord(word, word)
	end
	if currentWord and currentWordChars then
		drawWord(currentWord, currentWord:sub(1, 1 + currentWordChars))
	end

	if character then
		local sprite = charSprites[posedCharacter()]
		if not sprite then sprite = charSprites[character] end
		if sprite then
			local sp = 20

			local bop = 0
			if not nobop[character] and genericTimer ~= nil and genericTimerBop then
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
		end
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
	if char == "^" or char == "." or char == "!" or char == "?" or char == "\"" or char == "&" or char == "/" then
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
	wx, wy = iwx, iwy()
	for _, head in ipairs(builderTarget) do
		if head.type == "clear" then
			break
		elseif head.type == "linebreak" then
			drawWord("\n", nil)
		elseif head.type == "word" then
			drawWord(head.data, nil)
		end
	end

	return wy - iwy()
end

local function shouldWeActuallyWaitThough()
	if currentWord and currentWordChars < #currentWord then
		return true
	end

	for _, head in ipairs(builderTarget) do
		if head.type == "clear" then
			break
		elseif head.type == "callback" then
			break
		elseif head.type == "word" then
			return true
		end
	end

	return false
end

function clearText()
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
		else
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
			elseif head.type == "callback" then
				head.data()
				character = nil
				pose = nil
				return
			end

			if #builderTarget == 1 then
				builderTarget = nil
			else
				table.remove(builderTarget, 1)
			end
		end
	end
end
-- }}}
