import mesa


class Person(mesa.Agent):
    def __init__(self, model):
        super().__init__(model)
        self.opinion = model.random.random()


class Deffuant(mesa.Model):
    def __init__(self, seed, n, d=0.3, mu=0.5):
        super().__init__(seed=seed)
        self.d, self.mu = d, mu
        Person.create_agents(self, n)

    def step(self):
        """Random pairs; partners closer than d move mu of the way toward each other."""
        people = list(self.agents)
        self.random.shuffle(people)
        for a, b in zip(people[0::2], people[1::2]):
            oa, ob = a.opinion, b.opinion
            if abs(oa - ob) < self.d:
                a.opinion = oa + self.mu * (ob - oa)
                b.opinion = ob + self.mu * (oa - ob)


import os, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), ".."))
from bench import bench

def run(seed, n):
    m = Deffuant(seed, n)
    for _ in range(100):
        m.step()

bench("Deffuant,small,Mesa", lambda s: run(s, 1000))
bench("Deffuant,large,Mesa", lambda s: run(s, 10000))
