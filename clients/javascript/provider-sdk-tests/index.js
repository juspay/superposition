import { OpenFeature } from "@openfeature/server-sdk";
import {
  LocalResolutionProvider,
  SuperpositionAPIProvider,
  HttpDataSource,
  FileDataSource,
  AuthMethod,
  RefreshStrategy,
} from "superposition-provider";
import {
  SuperpositionClient,
  CreateWorkspaceCommand,
  CreateDimensionCommand,
  CreateDefaultConfigCommand,
  CreateContextCommand,
  CreateExperimentCommand,
  RampExperimentCommand,
  CreateOrganisationCommand,
} from "superposition-sdk";
import assert from "assert";
import { fileURLToPath } from "node:url";

const WORKSPACE_ID = "jsprovidertest";

const SuperpositionSDKConfig = {
  endpoint: "http://localhost:8080",
  token: {
    token: "12131",
  },
};

const client = new SuperpositionClient(SuperpositionSDKConfig);

async function createOrganisation() {
  const command = new CreateOrganisationCommand({
    name: "jstestorg",
    admin_email: "admin@jstestorg.com",
  });

  try {
    const response = await client.send(command);
    console.log(
      "Organisation created successfully:",
      response.name,
      "with ID:",
      response.id
    );
    return response.id;
  } catch (e) {
    console.error("An exception occurred while creating organization:", e);
    throw e;
  }
}

async function createWorkspace(org_id, workspace_name) {
  let command = new CreateWorkspaceCommand({
    org_id,
    workspace_name,
    workspace_admin_email: "test@tests.com",
    workspace_status: "ENABLED",
    allow_experiment_self_approval: true,
    auto_populate_control: false, // disable auto populate control for testing experiment
    enable_context_validation: true,
    enable_change_reason_validation: true,
  });
  try {
    const response = await client.send(command);
    console.log("Workspace created!\n", response);
  } catch (e) {
    console.error("An exception occurred while creating a workspace: ", e);
    throw e;
  }
}

async function create_dimensions(org_id, workspace_id) {
  let dimensions = [
    {
      workspace_id,
      org_id,
      dimension: "name",
      position: 1,
      schema: {
        type: "string",
      },
      description: "customer name dimension",
      change_reason: "adding name dimension",
      dimension_type: {
        REGULAR: {},
      },
    },
    {
      workspace_id,
      org_id,
      dimension: "city",
      position: 2,
      schema: {
        type: "string",
      },
      description: "city dimension",
      change_reason: "adding city dimension",
      dimension_type: {
        REGULAR: {},
      },
    },
    {
      workspace_id,
      org_id,
      dimension: "customers",
      position: 1,
      schema: {
        type: "string",
        enum: ["platinum", "gold", "otherwise"],
        definitions: {
          platinum: {
            in: [{ var: "name" }, ["Agush", "Sauyav"]],
          },
          gold: {
            in: [{ var: "name" }, ["Angit", "Bhrey"]],
          },
        },
      },
      description: "customers dimension",
      change_reason: "adding customers dimension",
      dimension_type: {
        LOCAL_COHORT: "name",
      },
    },
  ];

  console.log("Creating dimensions:");
  for (const dimension of dimensions) {
    let command = new CreateDimensionCommand(dimension);
    try {
      let response = await client.send(command);
      console.log("  - Created dimension:", response.dimension);
    } catch (e) {
      console.error(
        "Error occurred while creating dimension:",
        dimension.dimension,
        e
      );
      throw e;
    }
  }
}

async function create_default_configs(org_id, workspace_id) {
  let configs = [
    {
      key: "price",
      value: 10000,
      schema: {
        type: "number",
        minimum: 0,
      },
      description: "price as a positive number",
      change_reason: "adding price config",
      workspace_id,
      org_id,
    },
    {
      key: "currency",
      value: "Rupee",
      schema: {
        type: "string",
        enum: ["Rupee", "Dollar", "Euro"],
      },
      description: "currency as an enum",
      change_reason: "adding currency config",
      workspace_id,
      org_id,
    },
  ];

  console.log("Creating default configs:");
  for (const config of configs) {
    let command = new CreateDefaultConfigCommand(config);
    try {
      let response = await client.send(command);
      console.log("  - Created config:", response.key);
    } catch (e) {
      console.error(
        "Error occurred while creating config:",
        config.key,
        e
      );
      throw e;
    }
  }
}

async function create_overrides(org_id, workspace_id) {
  let overrides = [
    {
      workspace_id,
      org_id,
      request: {
        context: {
          city: "Boston",
        },
        override: {
          currency: "Dollar",
        },
        description: "Bostonian",
        change_reason: "testing",
      },
    },
    {
      workspace_id,
      org_id,
      request: {
        context: {
          city: "Berlin",
        },
        override: {
          currency: "Euro",
        },
        description: "Berlin",
        change_reason: "testing",
      },
    },
    {
      workspace_id,
      org_id,
      request: {
        context: {
          customers: "platinum",
        },
        override: {
          price: 5000,
        },
        description: "platinum customer",
        change_reason: "testing",
      },
    },
    {
      workspace_id,
      org_id,
      request: {
        context: {
          customers: "gold",
        },
        override: {
          price: 8000,
        },
        description: "gold customers",
        change_reason: "testing",
      },
    },
    {
      workspace_id,
      org_id,
      request: {
        context: {
          name: "karbik",
        },
        override: {
          price: 1,
        },
        description: "edge case customer karbik",
        change_reason: "testing",
      },
    },
  ];

  console.log("Creating overrides:");
  for (const override of overrides) {
    let command = new CreateContextCommand(override);
    try {
      let response = await client.send(command);
      console.log("Created override:", JSON.stringify(response.value));
    } catch (e) {
      console.error(
        "Error occurred while creating override:",
        override,
        e
      );
      throw e;
    }
  }
}

async function create_experiments(org_id, workspace_id) {
  let experiments = [
    {
      workspace_id,
      org_id,
      name: "testexperiment",
      context: {
        city: "Bangalore",
      },
      variants: [
        {
          id: "testexperiment-control",
          variant_type: "CONTROL",
          overrides: {
            price: 8000, // Note: Using a different price to distinguish from default
          },
        },
        {
          id: "testexperiment-experimental",
          variant_type: "EXPERIMENTAL",
          overrides: {
            price: 7000,
          },
        },
      ],
      description: "test experimentation",
      change_reason: "a reason",
    },
  ];
  for (const experiment of experiments) {
    const command = new CreateExperimentCommand(experiment);
    try {
      let response = await client.send(command);
      console.log("Created experiment:", response.id);
      const command_two = new RampExperimentCommand({
        workspace_id,
        org_id,
        id: response.id,
        change_reason: "ramp the experiment",
        traffic_percentage: 50,
      });
      let response_two = await client.send(command_two);
      console.log("Ramped experiment to", response_two.traffic_percentage, "%");
    } catch (e) {
      console.error(
        "Error occurred while creating experiment:",
        experiment,
        e
      );
      throw e;
    }
  }
}

async function setupWithSDK(org_id, workspace_id) {
  console.log("\n=== Setting up test environment ===\n");
  await createWorkspace(org_id, workspace_id);
  await create_dimensions(org_id, workspace_id);
  await create_default_configs(org_id, workspace_id);
  await create_overrides(org_id, workspace_id);
  await create_experiments(org_id, workspace_id);
  console.log("\n=== Setup complete ===\n");
}

// Runs the shared scenario suite against a given provider. `testExperiments`
// gates the experiment case (a file-backed source, for instance, carries no
// experiments).
async function runProviderTests(label, provider, testExperiments = true) {
  console.log(`\n=== Starting OpenFeature tests: ${label} ===\n`);
  console.log("Running on CPU architecture:", process.arch);

  try {
    console.log("Provider created successfully");

    // Initialize the provider
    await OpenFeature.setProviderAndWait(provider);
    console.log("Provider initialized successfully\n");

    const ofClient = OpenFeature.getClient();

    // Test 1: Default values (no context)
    console.log("Test 1: Default values (no context)");
    {
      const context = {};
      const price = await ofClient.getNumberValue("price", 0, context);
      const currency = await ofClient.getStringValue(
        "currency",
        "",
        context
      );

      assert.strictEqual(price, 10000, "Default price should be 10000");
      assert.strictEqual(
        currency,
        "Rupee",
        "Default currency should be Rupee"
      );
      console.log("  ✓ Test passed\n");
    }

    // Test 2: Platinum customer - Agush, no city
    console.log("Test 2: Platinum customer - Agush (no city)");
    {
      const context = { name: "Agush" };
      const price = await ofClient.getNumberValue("price", 0, context);
      const currency = await ofClient.getStringValue(
        "currency",
        "",
        context
      );

      assert.strictEqual(
        price,
        5000,
        "Price should be default 5000 (platinum customer)"
      );
      assert.strictEqual(
        currency,
        "Rupee",
        "Currency should be default Rupee"
      );
      console.log("  ✓ Test passed\n");
    }

    // Test 3: Platinum customer - Sauyav, no city
    console.log("Test 3: Platinum customer - Sauyav (no city)");
    {
      const context = { name: "Sauyav", city: "Boston" };
      const price = await ofClient.getNumberValue("price", 0, context);
      const currency = await ofClient.getStringValue(
        "currency",
        "",
        context
      );

      assert.strictEqual(price, 5000, "Price should be 5000");
      assert.strictEqual(currency, "Dollar", "Currency should be dollar");
      console.log("  ✓ Test passed\n");
    }

    console.log("Test 4: Regular customer - John (no city)");
    {
      const context = { name: "John" };
      const price = await ofClient.getNumberValue("price", 0, context);
      const currency = await ofClient.getStringValue(
        "currency",
        "",
        context
      );

      assert.strictEqual(price, 10000, "Price should be default 10000");
      assert.strictEqual(
        currency,
        "Rupee",
        "Currency should be default Rupee"
      );
      console.log("  ✓ Test passed\n");
    }

    console.log("Test 5: Platinum customer - Sauyav with city Berlin");
    {
      const context = { name: "Sauyav", city: "Berlin" };
      const price = await ofClient.getNumberValue("price", 0, context);
      const currency = await ofClient.getStringValue(
        "currency",
        "",
        context
      );

      assert.strictEqual(price, 5000, "Price should be 5000");
      assert.strictEqual(
        currency,
        "Euro",
        "Currency should be Euro in Berlin"
      );
      console.log("  ✓ Test passed\n");
    }

    console.log("Test 6: Regular customer - John with city Boston");
    {
      const context = { name: "John", city: "Boston" };
      const price = await ofClient.getNumberValue("price", 0, context);
      const currency = await ofClient.getStringValue(
        "currency",
        "",
        context
      );

      assert.strictEqual(price, 10000, "Price should be default 10000");
      assert.strictEqual(
        currency,
        "Dollar",
        "Currency should be Dollar in Boston"
      );
      console.log("  ✓ Test passed\n");
    }

    console.log("Test 7: Edge case customer - karbik (specific override)");
    {
      const context = { name: "karbik" };
      const price = await ofClient.getNumberValue("price", 0, context);
      const currency = await ofClient.getStringValue(
        "currency",
        "",
        context
      );

      assert.strictEqual(price, 1, "Price should be 1 for karbik");
      assert.strictEqual(
        currency,
        "Rupee",
        "Currency should be default Rupee"
      );
      console.log("  ✓ Test passed\n");
    }

    console.log("Test 8: Edge case customer - karbik with city Boston");
    {
      const context = { name: "karbik", city: "Boston" };
      const price = await ofClient.getNumberValue("price", 0, context);
      const currency = await ofClient.getStringValue(
        "currency",
        "",
        context
      );

      assert.strictEqual(price, 1, "Price should be 1 for karbik");
      assert.strictEqual(
        currency,
        "Dollar",
        "Currency should be Dollar in Boston"
      );
      console.log("  ✓ Test passed\n");
    }
    if (testExperiments) {
      console.log("Test 9: Experiment case: Bangalore pricing");
      {
        const context = { city: "Bangalore", targetingKey: "test" };
        const price = await ofClient.getNumberValue("price", 0, context);
        const currency = await ofClient.getStringValue("currency", "", context);
        console.log(`  Retrieved price: ${price}, currency: ${currency}`);

        assert.strictEqual(true, price === 8000 || price === 7000, "Price should be either 8000 (control) or 7000 (experimental) in Bangalore");
        assert.strictEqual(currency, "Rupee", "Currency should be Rupee in Bangalore");
        console.log("  ✓ Experiment Test passed\n");
      }
    }

    console.log(`\n=== All tests passed: ${label} ===\n`);
  } catch (error) {
    console.error(`\n❌ Error running tests (${label}):`, error);
    throw error;
  }
}

async function runDemo(org_id, workspace_id) {
  const options = {
    endpoint: "http://localhost:8080",
    auth: AuthMethod.token("12345678"),
    orgId: org_id,
    workspaceId: workspace_id,
    requestTimeoutMilliseconds: 30_000,
  };
  // Wrong workspace: every call to the primary fails, forcing the file fallback.
  const wrongOptions = {
    endpoint: "http://localhost:8080",
    auth: AuthMethod.token("12345678"),
    orgId: org_id,
    workspaceId: "wrongworkspace",
    requestTimeoutMilliseconds: 30_000,
  };

  try {
    // Flow A: LocalResolutionProvider over an HttpDataSource, refreshed by polling.
    //    The HTTP source supports experiments, so the provider fetches config +
    //    experiments at init.
    await runProviderTests(
      "LocalResolutionProvider with HTTP data source (polling)",
      new LocalResolutionProvider(
        new HttpDataSource(options),
        undefined,
        RefreshStrategy.polling(10000)
      ),
      true
    );

    // Flow B: SuperpositionAPIProvider — server-side resolution, no local cache.
    await runProviderTests(
      "SuperpositionAPIProvider",
      new SuperpositionAPIProvider(options),
      true
    );

    // Flow C: LocalResolutionProvider whose HTTP primary fails, falling back to a
    //    file. The file source carries no experiments, so the experiment case is
    //    skipped.
    await runProviderTests(
      "LocalResolutionProvider with failing HTTP primary and file fallback",
      new LocalResolutionProvider(
        new HttpDataSource(wrongOptions),
        new FileDataSource(fileURLToPath(new URL("config.toml", import.meta.url))),
        RefreshStrategy.polling(10000)
      ),
      false
    );

    // Flow D: LocalResolutionProvider over HTTP with the OnDemand refresh strategy,
    //    exercising the lazy TTL refresh path (experiments supported).
    await runProviderTests(
      "LocalResolutionProvider with HTTP data source (on-demand refresh)",
      new LocalResolutionProvider(
        new HttpDataSource(options),
        undefined,
        RefreshStrategy.onDemand(300000, true, 3000)
      ),
      true
    );
  } finally {
    await OpenFeature.close();
    console.log("OpenFeature closed successfully");
  }
}

console.log(
  "Starting Superposition OpenFeature demo and tests (JavaScript)..."
);

try {
  const ORG_ID = await createOrganisation();
  await setupWithSDK(ORG_ID, WORKSPACE_ID);
  await runDemo(ORG_ID, WORKSPACE_ID);
} catch (error) {
  console.error("\n❌ Test suite failed:", error);
  process.exit(1);
}
