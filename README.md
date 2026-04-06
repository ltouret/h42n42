# H42N42

A real-time browser game built with OCaml and the Eliom web framework. Manage a colony of **creets** — small living entities that roam, get sick, evolve, and die. Your goal is to keep at least one creet healthy for as long as possible.

## Game Demo
[🎮 Play H42N42 Live](https://game.ltouret.dev)

## Game Rules

- **Creets** spawn as healthy (green) and move randomly around the screen.
- The **river** (blue zone, top 5%) makes healthy creets **sick** (grey) on contact.
- **Drag** a sick creet to the **hospital** (red zone, bottom 5%) to **cure** it.
- Sick creets can **contaminate** healthy creets on collision.
- After some time (10% chance every 10 seconds), sick creets **evolve** into one of two variants:
  - **Berserk** (orange): grows in size until it explodes at 400% their original size and dies after around 2,5 minutes.
  - **Mean** (purple): shrinks and actively hunts the closest healthy creet, then dies after 60 seconds.
- Berserk and Mean creets **cannot be grabbed or cured**.
- A new creet spawns every 3 seconds and global speed increases every 15 seconds.
- **Game over** when no healthy creets remain. Click the death screen to restart.

## Prerequisites

- [Docker](https://docs.docker.com/get-docker/)
- [Docker Compose](https://docs.docker.com/compose/install/)

## Installation & Setup

1. Clone the repository:
   ```bash
   git clone https://github.com/ltouret/h42n42
   cd h42n42
   ```

2. Build and start the application:
   ```bash
   docker compose up --build
   ```
   This builds the Docker image (OCaml 4.14 + Eliom + js_of_ocaml), copies the source code, compiles the project inside the container, and starts the Ocsigen server.

## Accessing the Application

Open your browser and navigate to:

```
http://localhost:8080
```

## Project Structure

```
src/
  engine.eliom            — Client-side game engine (creet behavior, spawning, collisions)
  h42n42.eliom            — Server-side Eliom app (routing, HTML page)
static/
  favicon.ico             - Biohazard favicon
  css/h42n42.css          — Game styling and animations
  assets/game-over.png    — Static assets (game over screen image)
```

## Development

For development with hot-reload (watches `src/` and auto-rebuilds on changes):

```bash
docker compose -f docker-compose.dev.yml up --build
```