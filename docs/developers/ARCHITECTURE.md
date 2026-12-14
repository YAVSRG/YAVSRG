---
title: Architecture
---

Anatomy of this repo by project
Each project's dependencies are above it in this list

## Prelude
Core library implementing the algorithms and logic behind all the rhythm game stuff
Responsible for:
- Chart formats, parsing and conversions
- Chart mods
- Rulesets and score calculation
- Difficulty rating and pattern analysis
- Skin configuration

Depended on by both the game client and server so they can share all of these

Tests are in Prelude.Tests

## Prelude.Web
Core library implementing communication between the client and server
Responsible for:
- Socket-based packets for real time communication e.g. in multiplayer lobbies
- HTTP-based messages for scores/stats/friends/etc

## Prelude.State
Core library controlling state and saved data for the Interlude client
Responsible for:
- Database of installed charts
- Database of scores, collections, stats, etc
- Searching, sorting, filtering of charts by query
- Imports and Exports
- Network/Multiplayer lobby state and connection to the server
- Overall game state

Tests are in:
- Prelude.State.Tests (unit tests)
- Prelude.Playground (ad-hoc experiments ground)

## Percyqaz.Flux
Core game engine/framework
Responsible for:
- Window creation
- Rendering (OpenGL)
- Input
- Audio
- Base components forming the UI of the game

## Interlude
Game client itself, built as an executable
The goal is for Interlude to be as thin as possible, essentially all it should do is:
- Initialise its state using Prelude.State
- Initialise a game window and UI using Percyqaz.Flux
- Connect both together

There are several things the Interlude client project still does that should be moved to Prelude.State in the future, but this is the intent

## Interlude.Web.Server
All-in-one game server, built as a docker image
Responsible for:
- Authentication via Discord
- Discord bot (admin management tools and user commands)
- Socket server and multiplayer lobbies
- HTTP server and API for scores/stats/friends/etc

Tests are in:
- Interlude.Web.Tests.Domain
- Interlude.Web.Tests.Client
- Interlude.Web.Tests.Integration

## YAVSRG.CLI
Contains meta-tools to help with working on other projects in this repository
This is what gets built and run by `./scripts/yavsrg.sh`
Responsible for:
- Making zipped builds of the game client
- Managing localisation files
- Generating the website from template files
- Various other maintenance tools