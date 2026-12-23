import mesa
from mesa.discrete_space import CellAgent, OrthogonalVonNeumannGrid


# Forest Fire percolation (von Neumann-4 bounded grid, density 0.60, left-edge ignition)
class Tree(CellAgent):
    def __init__(self, model, cell, state):
        super().__init__(model)
        self.cell = cell
        self.state = state  # 0 empty, 1 tree, 2 burning, 3 burnt


class ForestFire(mesa.Model):
    def __init__(self, seed, w):
        super().__init__(seed=seed)
        self.grid = OrthogonalVonNeumannGrid((w, w), torus=False, capacity=1, random=self.random)
        rng = self.random
        self.burning = []
        for cell in self.grid.all_cells:
            x, _ = cell.coordinate
            if rng.random() < 0.60:
                st = 2 if x == 0 else 1
            else:
                st = 0
            t = Tree(self, cell, st)
            if st == 2:
                self.burning.append(t)

    def step(self):
        next_burning = []
        for t in self.burning:
            t.state = 3
            for c in t.cell.neighborhood:
                nb = c.agents[0]
                if nb.state == 1:
                    nb.state = 2
                    next_burning.append(nb)
        self.burning = next_burning


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, w):
    m = ForestFire(seed, w)
    for _ in range(400):
        if not m.burning:
            break
        m.step()

bench("Fire,small,Mesa", lambda s: run(s, 50))
bench("Fire,large,Mesa", lambda s: run(s, 100))
