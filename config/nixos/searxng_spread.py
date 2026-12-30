# A SearXNG plugin that asks a query's engines one at a time, in a random order that favours those of a higher `weight`, until one has results, and keeps those for a day: each engine sees few of the queries, and one that refuses costs nothing.

import random
import time

from searx.engines import engines
from searx.plugins import Plugin, PluginInfo

DAY = 24 * 60 * 60


class Spread(Plugin):
    id = "spread"

    def __init__(self, config):
        super().__init__(config)
        self.info = PluginInfo(id=self.id, name="Spread", description="Asks one engine at a time.", preference_section="general")
        self.kept = {}

    def pre_search(self, request, search):
        now = time.monotonic()
        self.kept = {query: (since, found) for query, (since, found) in self.kept.items() if now - since < DAY}
        query = search.search_query
        key = repr(query)
        if key in self.kept:
            search.result_container = self.kept[key][1]
            return False
        asked = query.engineref_list
        for engine in sorted(asked, key=lambda engine: random.random() ** (1 / engines[engine.name].weight), reverse=True):
            query.engineref_list = [engine]
            search.start_time = time.perf_counter()
            search.search_standard()
            if search.result_container.main_results_map:
                self.kept[key] = (now, search.result_container)
                break
        query.engineref_list = asked
        return False
