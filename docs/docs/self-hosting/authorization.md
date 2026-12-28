---
title: Authorization
description: "How Superposition decides what an authenticated user may do with Casbin: domains, policies, groups, roles, action groups and dimension rules."
---

# Authorization

Authorization (`auth_z`) decides what an authenticated user is allowed to do.
Authentication, which establishes who the user is, is covered on the
[Authentication](./authentication.md) page.

Two providers are available, chosen with `AUTH_Z_PROVIDER`:

| Value      | Behaviour                                                         |
| ---------- | ----------------------------------------------------------------- |
| `DISABLED` | Every authenticated request is allowed.                           |
| `CASBIN`   | Requests are checked against policies stored in the Casbin table. |

The Casbin settings are listed in
[Environment Variables → Authorization](./environment-variables.md#authorization).

## Domains

Every rule belongs to a domain, and every request is checked in one. There are
three levels:

| Level        | Domain                 | Used for                                               |
| ------------ | ---------------------- | ------------------------------------------------------ |
| Admin        | `*`                    | Instance-wide rules. Organisation and admin endpoints. |
| Organisation | `{org_id}_*`           | Rules for every workspace in the organisation.         |
| Workspace    | `{org_id}_{workspace}` | Rules for a single workspace.                          |

A workspace request is checked in its workspace domain, but a rule defined at
the workspace's organisation domain or at `*` also applies to it.

## Building blocks

### Policies

A policy grants a subject an action on a resource:

| Field       | Meaning                                                                                                                                             |
| ----------- | --------------------------------------------------------------------------------------------------------------------------------------------------- |
| `sub`       | A user (email), a group or a role name.                                                                                                             |
| `domain`    | The domain the policy is defined in: the domain of the endpoint it was created through.                                                             |
| `obj`       | A resource such as `default_config`, `context`, `experiment`, `dimension` or `workspace`, or `*`.                                                   |
| `act`       | An action (for example `get`, `update`), an action group (for example `read`), or `*`.                                                              |
| `attr`      | A key pattern, for resources that check individual keys. Defaults to `*` (all keys).                                                                |
| `dimension` | Limits the policy to contexts, experiments and experiment groups whose condition matches. Defaults to all. See [Dimension rules](#dimension-rules). |

Every user can read workspaces, so that workspace listings work. This rule is
part of the seed data.

### Groups and roles

Policies are usually given to a group or a role rather than to each person:

- A **group** is a set of people, for example `payments-team`. A group can
  hold roles.
- A **role** is a named set of policies, for example `reader`. A role can also
  hold other roles.

A name has to be defined as a group or a role before anything can be linked to
it. A definition belongs to a domain and can be used at that domain and every
level below it: a role defined at `{org_id}_*` can be used in every workspace
of that organisation. A subject that is not defined as a group or role is a
person.

A link connects a person, group or role to a group or role in a domain. A link
at the organisation domain applies to every workspace in that organisation.
Links are checked when they are created:

- The target must be a group or role defined at the link's level or above.
- A name defined below the link's domain cannot be used in it.
- A role cannot be a member of a group.
- Links cannot form a cycle, and a chain can be at most 5 links long.

`*` is the built-in **Everyone** group. Linking `*` to a role gives that role
to every user. Everyone cannot be deleted, and nothing can be linked into it.

A group or role cannot be deleted while a link or policy at its domain or below
still uses it. Defining a name that links or policies already use is rejected,
unless `adopt=true` is passed to define the existing name.

The seed data (`casbin.sql`) defines the roles `admin` (everything), `reader`
(every `read` action), and a `<resource>_reader` role for each resource.
Creating an organisation links its `admin_email` to `admin` at `{org_id}_*`.

### Action groups

An action group bundles resource actions under one name, so that a policy can
grant `act: read` instead of listing every read endpoint.

- **Global action groups** are managed through the admin endpoints and apply
  everywhere. The seed data maps every read endpoint to `read`.
- **Domain action groups** are managed through the organisation and workspace
  endpoints. A group defined at an organisation applies to every workspace in
  that organisation.

### Key patterns

For resources that check individual keys (`default_config`, `context` and
`experiment`), `attr` holds a glob such as `pricing.*`:

| Syntax                     | Matches                                            |
| -------------------------- | -------------------------------------------------- |
| `*`                        | Any sequence of characters, including `.` and `/`. |
| `?`                        | Any single character.                              |
| `[abc]`, `[a-z]`, `[!abc]` | One character from (or not from) the set.          |
| `{a,b}`                    | Either alternative.                                |

To match a special character literally, put it in brackets: `[[]` matches `[`.
Creating a policy with an invalid pattern (for example `hidden[`) is rejected
with `400`. A stored policy with an invalid pattern matches no key.

Requests are checked twice:

1. The middleware checks the request with key `*`. It passes if the user could
   be allowed on any key.
2. The handler then checks each key the request touches.

### Dimension rules

Contexts, experiments and experiment groups apply under a condition such as
`{"country": "IN", "build": 42}`. A policy's `dimension` limits it to items
whose condition matches:

| `dimension`                                                       | Applies to                                                                                                                                                 |
| ----------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `{ "type": "all" }` (default)                                     | Every item, including ones with an empty condition.                                                                                                        |
| `{ "type": "any_value", "dimension": "country" }`                 | Items whose condition sets `country` to any value.                                                                                                         |
| `{ "type": "exact", "dimension": "country", "value": "IN" }`      | Items with `country` equal to `"IN"`. The value keeps its JSON type, so `1` and `"1"` are different.                                                       |
| `{ "type": "pattern", "dimension": "version", "pattern": "v1*" }` | Items whose string value for `version` matches the glob. Uses the [key pattern](#key-patterns) syntax; it must contain a glob character and no `"` or `\`. |

An item is allowed when at least one dimension in its condition is allowed: a
policy for `country = IN` covers `{"country": "IN", "build": 42}`. An item with
an empty condition is covered only by a policy whose dimension is `all`.

Conditions are checked on:

- **Contexts:** get, create, update, move (both the old and the new
  condition), delete and bulk operations.
- **Experiments:** get, create, update, ramp, pause, resume, conclude and
  discard.
- **Experiment groups:** get, create, update, add and remove members, delete
  and backfill.

List endpoints are not filtered by dimension. The middleware checks them with
dimension `*`, which passes if the user could be allowed for any dimension.

Set `AUTH_Z_DIMENSION_RULES=false` to stop checking conditions. Existing
policies then apply whatever their dimension, and new policies can only use
`all`.

## How a request is decided

A policy applies to a request when all of these match:

- **Domain:** the policy is defined at the request's domain, its
  organisation, or `*`.
- **Subject:** the policy names the user, a group or role the user reaches
  through links made at the request's domain, its organisation or `*`, or a
  role linked to Everyone. One chain can mix levels: a user added to a group
  in a workspace gets the roles that group holds at the organisation, in that
  workspace only.
- **Resource:** the same resource, or `*`.
- **Action:** the same action, `*`, or an action group that contains the
  action.
- **Key:** the policy's key pattern matches the key, or either side is `*`.
- **Dimension:** the policy's dimension matches the item's condition, as
  described in [Dimension rules](#dimension-rules).

A request is allowed when at least one policy applies. Otherwise it gets a
`403`: `You are not authorized to perform this action.`

## Policy API

The same endpoints are available at three scopes. The domain comes from the
scope and the request headers:

| Scope        | Base path                 | Headers                   | Domain                 |
| ------------ | ------------------------- | ------------------------- | ---------------------- |
| Admin        | `/authz/admin/casbin`     | none                      | `*`                    |
| Organisation | `/authz/org/casbin`       | `x-org-id`                | `{org_id}_*`           |
| Workspace    | `/authz/workspace/casbin` | `x-org-id`, `x-workspace` | `{org_id}_{workspace}` |

| Endpoint                  | Method            | Body                                             | Response                                                                                                                                                                                                                      |
| ------------------------- | ----------------- | ------------------------------------------------ | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `/policy`                 | GET               |                                                  | Policies that apply in this domain, including ones defined at higher levels: `[{ "sub", "domain", "obj", "act", "attr", "dimension" }]`                                                                                       |
| `/policy`                 | POST              | `{ "sub", "obj", "act", "attr"?, "dimension"? }` | `{ "message" }`. 400 if `attr` or `dimension` is not valid, if `sub` is a group or role defined below this domain, or if `act` is not an action of `obj` (with `obj` = `*`, `act` must be `*` or an action of some resource). |
| `/policy`                 | DELETE            | `{ "sub", "obj", "act", "attr"?, "dimension"? }` | `{ "message" }`.                                                                                                                                                                                                              |
| `/roles`                  | GET, POST, DELETE | `{ "user", "role" }`                             | Links in this domain. GET returns `[{ "user", "role", "domain" }]`. POST returns 400 if the link breaks a rule in [Groups and roles](#groups-and-roles).                                                                      |
| `/collectives`            | GET               |                                                  | Groups and roles usable in this domain, including ones defined at higher levels: `[{ "name", "domain", "kind" }]`.                                                                                                            |
| `/collectives?adopt=bool` | POST              | `{ "name", "kind": "group" \| "role" }`          | `{ "message" }`. 400 if the name is already defined, or is in use and `adopt` is not `true`.                                                                                                                                  |
| `/collectives`            | DELETE            | `{ "name", "kind" }`                             | `{ "message" }`. 400 if it is built in, not defined at this level, or still in use.                                                                                                                                           |
| `/domain-action-groups`   | GET, POST, DELETE | `{ "resource", "action", "action_group" }`       | Organisation and workspace scopes only. GET returns `[{ "resource", "action", "action_group", "domain" }]`.                                                                                                                   |
| `/action-groups`          | GET, POST, DELETE | `{ "resource", "action", "action_group" }`       | Admin scope only. GET returns `[{ "resource", "action", "action_group", "domain": null }]`.                                                                                                                                   |
| `/resource-action-map`    | GET               |                                                  | Resources with their actions and action groups.                                                                                                                                                                               |

Example: define an `analyst` role in one workspace and let it update pricing
default configs for India:

```bash
curl -X POST "$HOST/authz/workspace/casbin/collectives" \
  -H "Authorization: Bearer $TOKEN" \
  -H "x-org-id: acme" -H "x-workspace: app" \
  -H "Content-Type: application/json" \
  -d '{"name": "analyst", "kind": "role"}'

curl -X POST "$HOST/authz/workspace/casbin/policy" \
  -H "Authorization: Bearer $TOKEN" \
  -H "x-org-id: acme" -H "x-workspace: app" \
  -H "Content-Type: application/json" \
  -d '{"sub": "analyst", "obj": "context", "act": "update", "attr": "pricing.*",
       "dimension": {"type": "exact", "dimension": "country", "value": "IN"}}'
```

## Propagation

Each instance reloads policies from the database when it handles a request
more than `CASBIN_POLICY_REFRESH_INTERVAL` seconds after its last reload. A
change made through one instance can take that long to apply on the others.
