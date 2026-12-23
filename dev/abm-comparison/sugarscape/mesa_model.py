import math
import mesa
from mesa.discrete_space import CellAgent, OrthogonalVonNeumannGrid


# Sugarscape (Epstein & Axtell 1996, Growing Artificial Societies) -- Rule M + Rule G1
class Forager(CellAgent):
    def __init__(self, model, cell, vision, metabolism, wealth):
        super().__init__(model)
        self.cell = cell
        self.vision = vision
        self.metabolism = metabolism
        self.wealth = wealth


AXES4 = ((1, 0), (-1, 0), (0, 1), (0, -1))


class Sugarscape(mesa.Model):
    def __init__(self, seed, side, n_people):
        super().__init__(seed=seed)
        self.side = side
        self.grid = OrthogonalVonNeumannGrid((side, side), torus=True, capacity=1, random=self.random)
        p1 = round(side * 0.30)
        p2 = round(side * 0.70)
        sig2 = 2.0 * (side * 0.18) ** 2
        exp = math.exp
        self.cell_map = {}
        self.cap = {}
        self.sugar = {}
        for cell in self.grid.all_cells:
            x, y = cell.coordinate
            self.cell_map[(x, y)] = cell
            v1 = 4.0 * exp(-((x + 1 - p1) ** 2 + (y + 1 - p2) ** 2) / sig2)
            v2 = 4.0 * exp(-((x + 1 - p2) ** 2 + (y + 1 - p1) ** 2) / sig2)
            c = round(max(v1, v2))
            self.cap[(x, y)] = c
            self.sugar[(x, y)] = c

        cells = list(self.grid.all_cells)
        self.random.shuffle(cells)
        rng = self.random
        self.foragers = [
            Forager(self, cells[i], rng.randint(1, 6), rng.randint(1, 4), rng.randint(5, 25))
            for i in range(n_people)
        ]

    def step(self):
        rng = self.random
        side = self.side
        sugar = self.sugar
        cmap = self.cell_map
        rng.shuffle(self.foragers)
        # 1. Rule M
        for a in self.foragers:
            x, y = a.cell.coordinate
            best_s = sugar[(x, y)]
            best_c = a.cell
            n_ties = 1
            for d in range(1, a.vision + 1):
                for dx, dy in AXES4:
                    nx = (x + dx * d) % side
                    ny = (y + dy * d) % side
                    c = cmap[(nx, ny)]
                    if c.is_empty:
                        s = sugar[(nx, ny)]
                        if s > best_s:
                            best_s = s
                            best_c = c
                            n_ties = 1
                        elif s == best_s and best_c is not a.cell:
                            n_ties += 1
                            if rng.random() * n_ties < 1.0:
                                best_c = c
            if best_c is not a.cell:
                a.cell = best_c

        # 2. harvest, pay metabolism, die if wealth <= 0
        alive = []
        for a in self.foragers:
            coord = a.cell.coordinate
            a.wealth += sugar[coord] - a.metabolism
            sugar[coord] = 0
            if a.wealth <= 0:
                a.remove()
            else:
                alive.append(a)
        self.foragers = alive

        # 3. Rule G1
        cap = self.cap
        for coord, c in cap.items():
            s = sugar[coord] + 1
            sugar[coord] = s if s < c else c


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, side, np, ticks):
    m = Sugarscape(seed, side, np)
    for _ in range(ticks):
        m.step()

bench("Sugarscape,small,Mesa", lambda s: run(s, 30, 200, 100))
bench("Sugarscape,large,Mesa", lambda s: run(s, 50, 400, 200))
