import assert from "node:assert/strict";
import { once } from "node:events";
import { createServer } from "node:http";
import { test } from "node:test";
import { ExperimentationClient } from "superposition-provider";

test("experiment refresh preserves unallocated bucket indexes", async (t) => {
    const experimentId = "123";
    const assigned = {
        experiment_id: experimentId,
        variant_id: "123-control",
    };
    const buckets = Array(100).fill(null);
    buckets[69] = assigned;
    const dense = Array(100).fill(assigned);
    const requests = [];

    const server = createServer((request, response) => {
        request.resume();
        const route = new URL(request.url, "http://127.0.0.1").pathname;
        requests.push(route);
        response.setHeader("content-type", "application/json");
        if (route === "/experiments/list") {
            response.end(
                JSON.stringify({
                    data: [
                        {
                            id: experimentId,
                            status: "INPROGRESS",
                            context: {},
                            traffic_percentage: 100,
                            variants: [],
                        },
                    ],
                    total_items: 1,
                    total_pages: 1,
                }),
            );
        } else if (route === "/experiment-groups/list") {
            response.end(
                JSON.stringify({
                    data: [
                        {
                            id: "partial",
                            context: {},
                            traffic_percentage: 70,
                            member_experiment_ids: [experimentId],
                            group_type: "USER_CREATED",
                            buckets,
                        },
                        {
                            id: "dense",
                            context: {},
                            traffic_percentage: 100,
                            member_experiment_ids: [experimentId],
                            group_type: "SYSTEM_GENERATED",
                            buckets: dense,
                        },
                    ],
                    total_items: 2,
                    total_pages: 1,
                }),
            );
        } else {
            response.statusCode = 404;
            response.end("{}");
        }
    });
    server.listen(0, "127.0.0.1");
    await once(server, "listening");

    let refreshes = 0;
    const client = new ExperimentationClient(
        {
            endpoint: `http://127.0.0.1:${server.address().port}`,
            token: "test-token",
            org_id: "test-org",
            workspace_id: "test-workspace",
        },
        { refreshStrategy: { ttl: 60 } },
        () => refreshes++,
    );
    try {
        await client.initialize();
        assert.deepEqual(requests, [
            "/experiments/list",
            "/experiment-groups/list",
        ]);
        assert.equal(refreshes, 1, "the complete snapshot must be published");
        assert.equal(client.getCachedExperiments()[0].id, experimentId);
        const groups = client.getCachedExperimentGroups();
        assert.deepEqual(
            groups.map((group) => group.id),
            ["partial", "dense"],
        );
        // This is the JSON shape consumed by the native cache. A sparse
        // bucket is a slot, not a missing entry that can be filtered out.
        assert.deepEqual(JSON.parse(JSON.stringify(groups[0].buckets)), buckets);
        assert.deepEqual(groups[1].buckets, dense);
        t.diagnostic(
            `published ${refreshes} refresh; partial group: ${groups[0].buckets.length} slots, ` +
                `slot 68 = ${groups[0].buckets[68]}, slot 69 = ${groups[0].buckets[69].variant_id}, ` +
                `slot 70 = ${groups[0].buckets[70]}; dense group retained`,
        );
    } finally {
        await client.close();
        const closed = once(server, "close");
        server.close();
        server.closeAllConnections?.();
        await closed;
    }
});
