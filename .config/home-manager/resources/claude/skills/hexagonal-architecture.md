---
name: hexagonal-architecture
description: Design, implement, and refactor Ports & Adapters systems with clear domain boundaries, dependency inversion, and testable service orchestration across TypeScript, Kotlin, Go, and Rust services. Use when introducing or refactoring toward Ports and Adapters, or when domain logic has become entangled with I/O.
metadata:
  origin: ECC
---

# Hexagonal Architecture

Hexagonal architecture (Ports and Adapters) keeps business logic independent from frameworks, transport, and persistence details. The domain depends on abstract ports it owns, and adapters implement or call those ports at the edges.

This skill uses a three-division structure: `core`, `app`, and `infr`.

- **`core`** is the domain. It holds `models`, `ports`, and `services`. It imports nothing outward.
- **`app`** holds adapters, split into `drivers` (inbound) and `driven` (outbound).
- **`infr`** holds raw technical plumbing that has no port of its own.

## When to Use

- Building new features where long-term maintainability and testability matter.
- Refactoring layered or framework-heavy code where domain logic is mixed with I/O concerns.
- Supporting multiple interfaces for the same operation (HTTP, CLI, queue workers, cron jobs).
- Replacing infrastructure (database, external APIs, message bus) without rewriting business rules.

Use this skill when the request involves boundaries, domain-driven design, refactoring tightly coupled services, or decoupling application logic from specific libraries.

## Core Concepts

### `core` — the domain

- **Models**: business data and behavior. Two kinds, both framework-free and immutable (transformations return new instances):
  - **Entity**: has identity — a stable `id` while its attributes change. Equality is by id, not fields. Two orders with identical amounts are still two different orders. `Order`, `User`, `Account`.
  - **Value object**: no identity, defined entirely by its values. Equality is by fields; immutable by nature — you never mutate one, you make a new one. `Money`, `EmailAddress`, `DateRange`, `OrderStatus`.
  - Rule of thumb: ask "do I care *which* one this is, or only *what* it is?" Which → entity. What → value object. Entities are usually built from value objects.
  - Keep both in one `models` folder. The distinction is a modeling pattern, not a directory split.
- **Ports**: interfaces that `core` owns, describing a capability it needs from the outside — persistence, external calls, clock, id generation. Ports model capabilities, not technologies. Because `core` owns them, dependency points inward: `app/driven` implements a `core` port.
- **Services**: orchestration. A service wires models and ports together to carry out an operation. A service usually fronts a single port, and may call other services directly. It validates invariants, coordinates domain rules, and returns plain data. The service's input and output types live beside it in `core`. A service never touches transport details (`req`, `res`, job payloads) or performs protocol/row mapping.

### `app` — the adapters

- **`drivers`** (inbound / driving): adapters that drive `core` forward — HTTP controllers, CLI commands, queue consumers, cron handlers. A driver converts protocol input into a service's input type, calls the service, and maps the output (or error) back to the protocol.
- **`driven`** (outbound / driven): adapters that `core` drives through ports — repositories, gateways, publishers. A driven adapter implements a `core` port and maps between the port's contract and the concrete API/ORM/query builder. It takes the handles it needs (a SQL pool, an SDK client) from `infr`.

### `infr` — the plumbing

Raw technical concerns that have no port of their own: SQL pool and connection creation, migrations, framework/server bootstrap, front-end live-reload, SDK client construction, env/config loading. A driven adapter (e.g. an auth repository) takes an `infr` handle (e.g. a SQL pool) to instantiate. `infr` is shared and top-level; a feature may hold its own `infr` only when the plumbing is truly feature-specific and nothing else uses it.

### Wiring

There is no "composition root." Each feature exposes an **entry** — its `index` file (`index.ts`, `mod.rs`, `init.lua`) — that exports a `build<Feature>(infra)` factory. The top-level **root entry** (`index.ts` / `main` / `mod.rs` / `init.lua`) constructs `infr` handles and calls each feature's `build` factory to assemble the system. This keeps wiring explicit and centralized, with no hidden global singletons or service-locator behavior.

## Dependency Direction

Dependencies always point inward toward `core`:

- `drivers` → `core` (call services), and → `infr` (server/framework bootstrap).
- `driven` → `core` (implement ports), and → `infr` (SQL pool, SDK clients).
- `core` service → `core` service (direct call), `core` service → `core` port.
- `core` → nothing external. It owns its ports and imports no framework or infrastructure.
- `infr` → nothing in the domain.

Reserve ports for crossing *out* of `core` (to `app` or `infr`). Between your own services, call directly `core` → `core`; a port there is indirection you rarely need.

## How It Works

### Step 1: Model the operation boundary

Define a service with a clear input and output type, both living in `core` beside the service. Keep transport details (Express `req`, GraphQL `context`, job payload wrappers) outside this boundary.

### Step 2: Define ports first

Identify every side effect as a `core` port:

- persistence (`OrderRepositoryPort`)
- external calls (`PaymentGatewayPort`)
- cross-cutting (`LoggerPort`, `ClockPort`)

Ports model capabilities, not technologies.

### Step 3: Implement the service as pure orchestration

The service receives ports (and other services) via constructor/arguments. It validates invariants, coordinates domain rules through models, and returns plain data.

### Step 4: Build adapters in `app`

- A `driver` converts protocol input to the service's input type and maps results back.
- A `driven` adapter implements a `core` port, mapping the contract to the concrete API/ORM, and takes its handles from `infr`.
- Mapping stays in adapters, never inside services.

### Step 5: Wire through entries

Each feature's entry exports `build<Feature>(infra)`, instantiating driven adapters (with `infr` handles) and injecting them into services. The root entry constructs `infr` and calls every feature's `build`.

### Step 6: Test per boundary

- Unit test services with fake ports and fake collaborating services.
- Integration test driven adapters against real infrastructure.
- E2E test user-facing flows through drivers.

## Architecture Diagram

```mermaid
flowchart LR
  Client["Client (HTTP/CLI/Worker)"] --> Driver["app/drivers (Inbound Adapter)"]
  Driver -->|"calls"| Service["core/services (Service)"]
  Service -->|"uses"| Port["core/ports (Interface)"]
  Service -->|"uses"| Model["core/models"]
  Driven["app/driven (Outbound Adapter)"] -->|"implements"| Port
  Driven -->|"uses handle from"| Infr["infr (SQL pool / SDK)"]
  Driven --> External["DB/API/Queue"]
```

## Suggested Module Layout

Feature-first, with the three divisions inside each feature and shared `infr` at the top level:

```text
src/
  index.ts                      # root entry: builds infr, calls each feature's build()
  infr/
    db/
      pool.ts                   # SQL pool creation
      migrate.ts
    config/
      env.ts
  features/
    orders/
      index.ts                  # feature entry: exports buildOrders(infra)
      core/
        models/
          Order.ts              # entity
          Money.ts              # value object
          OrderStatus.ts        # value object
        ports/
          OrderRepositoryPort.ts
          PaymentGatewayPort.ts
        services/
          createOrder.ts        # service + its input/output types
      app/
        drivers/
          http/
            createOrderRoute.ts
        driven/
          postgres/
            PostgresOrderRepository.ts
          stripe/
            StripePaymentGateway.ts
```

## TypeScript Example

### Models (`core/models`)

```typescript
// Money.ts — value object: equality by value, immutable.
export class Money {
  private constructor(
    readonly amountCents: number,
    readonly currency: string
  ) {}

  static of(amountCents: number, currency: string): Money {
    return new Money(amountCents, currency);
  }

  equals(other: Money): boolean {
    return this.amountCents === other.amountCents && this.currency === other.currency;
  }
}

// Order.ts — entity: identity by id, immutable transformations.
export class Order {
  private constructor(
    readonly id: string,
    readonly total: Money,
    readonly status: "pending" | "authorized",
    readonly authorizationId: string | null
  ) {}

  static create(input: { id: string; total: Money }): Order {
    return new Order(input.id, input.total, "pending", null);
  }

  markAuthorized(authorizationId: string): Order {
    return new Order(this.id, this.total, "authorized", authorizationId);
  }

  // Rebuild from a persisted row. Mapping from the row shape stays in the adapter;
  // this just reconstructs a valid Order from already-mapped fields.
  static rehydrate(input: {
    id: string;
    total: Money;
    status: "pending" | "authorized";
    authorizationId: string | null;
  }): Order {
    return new Order(input.id, input.total, input.status, input.authorizationId);
  }
}
```

### Ports (`core/ports`)

```typescript
import { Order } from "../models/Order";

export interface OrderRepositoryPort {
  save(order: Order): Promise<void>;
  findById(orderId: string): Promise<Order | null>;
}

export interface PaymentGatewayPort {
  authorize(input: { orderId: string; amountCents: number }): Promise<{ authorizationId: string }>;
}
```

### Service (`core/services`)

```typescript
import { Order } from "../models/Order";
import { Money } from "../models/Money";
import { OrderRepositoryPort } from "../ports/OrderRepositoryPort";
import { PaymentGatewayPort } from "../ports/PaymentGatewayPort";

// Input/output types live beside the service, in core.
export type CreateOrderInput = {
  orderId: string;
  amountCents: number;
  currency: string;
};

export type CreateOrderOutput = {
  orderId: string;
  authorizationId: string;
};

export class CreateOrderService {
  constructor(
    private readonly orders: OrderRepositoryPort,
    private readonly payments: PaymentGatewayPort
  ) {}

  async execute(input: CreateOrderInput): Promise<CreateOrderOutput> {
    const order = Order.create({
      id: input.orderId,
      total: Money.of(input.amountCents, input.currency),
    });

    const auth = await this.payments.authorize({
      orderId: order.id,
      amountCents: order.total.amountCents,
    });

    // markAuthorized returns a new Order; it does not mutate in place.
    const authorized = order.markAuthorized(auth.authorizationId);
    await this.orders.save(authorized);

    return { orderId: order.id, authorizationId: auth.authorizationId };
  }
}
```

### Driven adapter (`app/driven`)

```typescript
import { OrderRepositoryPort } from "../../core/ports/OrderRepositoryPort";
import { Order } from "../../core/models/Order";
import { Money } from "../../core/models/Money";
import { SqlClient } from "../../../../infr/db/pool"; // handle comes from infr

export class PostgresOrderRepository implements OrderRepositoryPort {
  constructor(private readonly db: SqlClient) {}

  async save(order: Order): Promise<void> {
    await this.db.query(
      "insert into orders (id, amount_cents, currency, status, authorization_id) values ($1, $2, $3, $4, $5)",
      [order.id, order.total.amountCents, order.total.currency, order.status, order.authorizationId]
    );
  }

  async findById(orderId: string): Promise<Order | null> {
    const row = await this.db.oneOrNone("select * from orders where id = $1", [orderId]);
    if (!row) return null;

    // Mapping from row shape to the domain model stays in the adapter.
    return Order.rehydrate({
      id: row.id,
      total: Money.of(row.amount_cents, row.currency),
      status: row.status,
      authorizationId: row.authorization_id,
    });
  }
}
```

### Driver adapter (`app/drivers`)

```typescript
import { Request, Response } from "express";
import { CreateOrderService } from "../../../core/services/createOrder";

export const createOrderRoute = (service: CreateOrderService) =>
  async (req: Request, res: Response) => {
    // Protocol input -> service input. Mapping stays in the driver.
    const output = await service.execute({
      orderId: req.body.orderId,
      amountCents: req.body.amountCents,
      currency: req.body.currency,
    });

    // Service output -> protocol response.
    res.status(201).json(output);
  };
```

### Feature entry (`features/orders/index.ts`)

```typescript
import { SqlClient } from "../../infr/db/pool";
import { StripeClient } from "../../infr/stripe/client";
import { PostgresOrderRepository } from "./app/driven/postgres/PostgresOrderRepository";
import { StripePaymentGateway } from "./app/driven/stripe/StripePaymentGateway";
import { CreateOrderService } from "./core/services/createOrder";
import { createOrderRoute } from "./app/drivers/http/createOrderRoute";

export const buildOrders = (infra: { db: SqlClient; stripe: StripeClient }) => {
  const orders = new PostgresOrderRepository(infra.db);
  const payments = new StripePaymentGateway(infra.stripe);
  const createOrder = new CreateOrderService(orders, payments);

  return {
    routes: { createOrder: createOrderRoute(createOrder) },
  };
};
```

### Root entry (`src/index.ts`)

```typescript
import { createPool } from "./infr/db/pool";
import { createStripe } from "./infr/stripe/client";
import { buildOrders } from "./features/orders";

const db = createPool(process.env.DATABASE_URL!);
const stripe = createStripe(process.env.STRIPE_KEY!);

const orders = buildOrders({ db, stripe });
// mount orders.routes.createOrder on the HTTP server, etc.
```

## Multi-Language Mapping

The same boundary rules hold across ecosystems; only syntax and the entry file change.

- **TypeScript/JavaScript**
  - `core/models`, `core/ports` (interfaces), `core/services` (classes/functions with constructor/argument injection).
  - `app/drivers`, `app/driven` adapters.
  - Entry: each feature's `index.ts` exports `build<Feature>(infra)`; root `src/index.ts` wires them.
- **Kotlin**
  - `core`: data classes/sealed types for models, interfaces for ports, classes with constructor injection for services.
  - `app.drivers`, `app.driven`: adapter classes implementing `core` ports.
  - Entry: a `build<Feature>` function per feature (manual, or Koin/Dagger module); a top-level `main`/application file wires them. Avoid service-locator patterns.
- **Go**
  - `core`: structs for models, small interfaces for ports owned by `core`, services as structs with interface fields plus `New...` constructors.
  - `app/drivers`, `app/driven`: adapter packages implementing `core` interfaces.
  - Entry: a `Build<Feature>` func per feature; wire in `cmd/<app>/main.go`, keeping constructors explicit.
- **Rust**
  - `core`: structs/enums for models, traits for ports, services as structs holding boxed/`impl Trait` port dependencies with `new` constructors.
  - `app::drivers`, `app::driven`: adapter types implementing `core` traits.
  - Entry: a `build_<feature>(infra)` function exported from each feature's `mod.rs`; the root `main.rs` constructs `infr` and calls them.

## Anti-Patterns to Avoid

- `core` models importing ORM models, web framework types, or SDK clients.
- Services reading directly from `req`, `res`, or queue metadata.
- Returning database rows directly from services without mapping to `core` models.
- Driven adapters calling drivers, or adapters calling each other directly instead of flowing through `core` services and ports.
- Putting protocol or row mapping inside a service instead of in the adapter.
- Spreading wiring across many files with hidden global singletons instead of feature entries and the root entry.
- Pushing plumbing that has no port (SQL pool, SDK client construction) into `core` or `app` instead of `infr`.

## Migration Playbook

1. Pick one vertical slice (single endpoint/job) with frequent change pain.
2. Extract a service boundary in `core` with explicit input/output types.
3. Introduce `core` ports around existing infrastructure calls; move the concrete calls into `app/driven` adapters that take handles from `infr`.
4. Move orchestration logic from controllers/services-of-old into the `core` service.
5. Keep old adapters, but make them delegate to the new service through a `driver`.
6. Add tests around the new boundary (service unit tests + driven adapter integration).
7. Repeat slice-by-slice; avoid full rewrites.

### Refactoring Existing Systems

- **Strangler approach**: keep current endpoints, route one operation at a time through new ports/adapters.
- **No big-bang rewrites**: migrate per feature slice and preserve behavior with characterization tests.
- **Facade first**: wrap legacy infrastructure behind `core` ports (implemented in `app/driven`) before replacing internals.
- **Wiring freeze**: centralize wiring in feature entries and the root entry early, so new dependencies do not leak into `core`.
- **Slice selection rule**: prioritize high-churn, low-blast-radius flows first.
- **Rollback path**: keep a reversible toggle or route switch per migrated slice until production behavior is verified.

## Testing Guidance (Same Boundaries)

- **Model tests**: test entities and value objects as pure business rules (no mocks, no framework setup); assert value-object equality and entity transformations.
- **Service unit tests**: test orchestration with fakes/stubs for ports and fake collaborating services; assert business outcomes and port interactions.
- **Driven adapter contract tests**: define shared contract suites at the port level and run them against each driven implementation.
- **Driver tests**: verify protocol mapping (HTTP/CLI/queue payload to service input, and output/error mapping back to protocol).
- **Adapter integration tests**: run driven adapters against real infrastructure (DB/API/queue) for serialization, schema/query behavior, retries, and timeouts.
- **End-to-end tests**: cover critical journeys through driver → service → driven adapter.
- **Refactor safety**: add characterization tests before extraction; keep them until the new boundary behavior is stable and equivalent.

## Best Practices Checklist

- `core` imports only internal types, its own models, ports, and other services.
- Every external dependency is represented by a `core` port, implemented in `app/driven`.
- Plumbing with no port lives in `infr`; adapters take handles from it.
- Validation occurs at boundaries (driver input + service invariants).
- Models are immutable: return new entities/value objects instead of mutating shared state.
- Errors are translated across boundaries (infra errors → domain errors).
- Wiring is explicit: feature entries export `build<Feature>(infra)`, the root entry assembles them.
- Services are testable with simple in-memory fakes for ports.
- Service-to-service calls are direct within `core`; ports are only for crossing out of `core`.
- Refactoring starts from one vertical slice with behavior-preserving tests.
- Language/framework specifics stay in `app` and `infr`, never in `core`.
