import math
import mesa
from mesa.discrete_space import CellAgent, OrthogonalMooreGrid


# Epstein (2002), "Modeling civil violence", PNAS 99, 7243-7250
class Person(CellAgent):
    def __init__(self, model, cell, risk, hardship):
        super().__init__(model)
        self.cell = cell
        self.is_cop = False
        self.risk = risk
        self.hardship = hardship
        self.active = False
        self.jail = 0


class Cop(CellAgent):
    def __init__(self, model, cell):
        super().__init__(model)
        self.cell = cell
        self.is_cop = True
        self.active = False
        self.jail = 0


class Rebellion(mesa.Model):
    def __init__(self, seed, side, vision):
        super().__init__(seed=seed)
        self.side = side
        self.vision = vision
        self.legitimacy = 0.82
        self.threshold = 0.1
        self.max_jail = 30
        self.grid = OrthogonalMooreGrid((side, side), torus=True, capacity=1, random=self.random)
        cells = list(self.grid.all_cells)
        self.random.shuffle(cells)
        n_people = round(side * side * 0.70)
        n_cops = round(side * side * 0.04)
        self.people = [
            Person(self, cells[i], self.random.random(), self.random.random())
            for i in range(n_people)
        ]
        self.cops = [Cop(self, cells[n_people + i]) for i in range(n_cops)]
        # precompute Euclidean vision offsets
        v2 = vision * vision
        self.vision_offsets = [
            (dx, dy)
            for dx in range(-vision, vision + 1)
            for dy in range(-vision, vision + 1)
            if (dx != 0 or dy != 0) and (dx * dx + dy * dy <= v2)
        ]
        self.cell_map = {c.coordinate: c for c in self.grid.all_cells}

    def step(self):
        rng = self.random
        side = self.side
        # 1. unjailed people & cops move to a random empty Moore neighbour
        movers = [p for p in self.people if p.jail == 0] + self.cops
        rng.shuffle(movers)
        for a in movers:
            empties = [c for c in a.cell.neighborhood if c.is_empty]
            if empties:
                a.cell = rng.choice(empties)

        # 2. simultaneous vision scan & active update
        leg = self.legitimacy
        thr = self.threshold
        offs = self.vision_offsets
        cmap = self.cell_map
        exp = math.exp
        new_active = []
        for p in self.people:
            if p.jail > 0:
                new_active.append(False)
            else:
                px, py = p.cell.coordinate
                C = 0
                A = 1
                for dx, dy in offs:
                    c = cmap[((px + dx) % side, (py + dy) % side)]
                    if not c.is_empty:
                        nb = c.agents[0]
                        if nb.is_cop:
                            C += 1
                        elif nb.active:
                            A += 1
                new_active.append((p.hardship * (1.0 - leg) - p.risk * (1.0 - exp(-2.3 * C / A))) > thr)

        active_people = []
        for p, act in zip(self.people, new_active):
            p.active = act
            if act:
                active_people.append(p)

        # 3. cops arrest random active people
        if active_people and self.cops:
            rng.shuffle(active_people)
            for p in active_people[:len(self.cops)]:
                p.active = False
                p.jail = rng.randint(1, self.max_jail)

        # 4. decrement jail
        for p in self.people:
            if p.jail > 0:
                p.jail -= 1


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, side, vision, ticks):
    m = Rebellion(seed, side, vision)
    for _ in range(ticks):
        m.step()

bench("Rebellion,small,Mesa", lambda s: run(s, 30, 4, 100))
bench("Rebellion,large,Mesa", lambda s: run(s, 50, 4, 150))
