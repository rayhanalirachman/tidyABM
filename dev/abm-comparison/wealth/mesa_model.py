import mesa


class Person(mesa.Agent):
    def __init__(self, model):
        super().__init__(model)
        self.money = 10


class Wealth(mesa.Model):
    def __init__(self, seed, n):
        super().__init__(seed=seed)
        Person.create_agents(self, n)

    def step(self):
        """Random pairs; a coin flip picks a giver among the members with money."""
        people = list(self.agents)
        self.random.shuffle(people)
        for a, b in zip(people[0::2], people[1::2]):
            if a.money > 0 and b.money > 0:
                giver, taker = (a, b) if self.random.random() < 0.5 else (b, a)
            elif a.money > 0:
                giver, taker = a, b
            elif b.money > 0:
                giver, taker = b, a
            else:
                continue
            giver.money -= 1
            taker.money += 1


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, n):
    m = Wealth(seed, n)
    for _ in range(100):
        m.step()

bench("Wealth,small,Mesa", lambda s: run(s, 1000))
bench("Wealth,large,Mesa", lambda s: run(s, 10000))
