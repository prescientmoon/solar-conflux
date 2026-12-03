local builderCharacter
local builderTarget

-- Dialogue builder fuckery
local function dbCharacter(character)
	builderCharacter = character
end

local function dbText(line)
	table.insert(builderTarget, { type="say", data=line })
end

local function dbNext()
	table.insert(builderTarget, { type="clear" })
end

local function dbPose(pose)
	table.insert(builderTarget, { type="pose", data=pose })
end

local function gameStartDialogue()
	builderTarget = {}
	dbCharacter(nil)
	dbText("Hi ^^! I'll let you go in just a second.")
	dbText("You can use Z, Space, or mouse clicks to go to the next dialogue box.")
	dbNext()
	dbText("!!")
	dbText("The rest will be explained as you go.")
	dbText("I'll leave you to it!")

	dbCharacter("devil")
	dbPose("scary")
	dbText("BE NOT AFRAID")
	dbNext()
	dbText("...")
	dbPose("!")
	dbNext()
	dbPose("normal")
	dbText("Oh, it's you.")
	dbNext()
	dbText("I've been awaiting your arrival.")
	dbNext()
	dbText("Must've really angered God for them to send all three of your sons in here, huh?")
	dbNext()
	dbText("What can you do, just God being God, I guess...")
	dbNext()

	-- Explain map mechanics, then reveal the three mystery rooms, and let the
	-- player go :3
end
