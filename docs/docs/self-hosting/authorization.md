---
title: Authorization
description: "How Superposition decides what an authenticated user may do with Casbin: domains, policies, roles, action groups and deny policies."
---

# Authorization

Authorization (`auth_z`) decides what an authenticated user is allowed to do.
Authentication, which establishes who the user is, is covered on the
[Authentication](./authentication.md) page.

Two providers are available, chosen with `AUTH_Z_PROVIDER`:

| Value | Behaviour |
|---|---|
| `DISABLED` | Every authenticated request is allowed. |
| `CASBIN` | Requests are checked against policies stored in the Casbin table. |

The Casbin settings are listed in
[Environment Variables → Authorization](./environment-variables.md#authorization).

## Domains

Every rule belongs to a domain, and every request is checked in one. There are
three levels:

| Level | Domain | Used for |
|---|---|---|
| Admin | `*` | Instance-wide rules. Organisation and admin endpoints. |
| Organisation | `{org_id}_*` | Rules for every workspace in the organisation. |
| Workspace | `{org_id}_{workspace}` | Rules for a single workspace. |

A workspace request is checked in its workspace domain, but a rule defined at
the workspace's organisation domain or at `*` also applies to it.

## Building blocks

### Policies

A policy grants a subject an action on a resource:

| Field | Meaning |
|---|---|
| `sub` | A user (email) or a role name. `*` in a deny policy means everyone. |
| `domain` | The domain the policy is defined in: the domain of the endpoint it was created through. |
| `obj` | A resource such as `default_config`, `context`, `experiment`, `dimension` or `workspace`, or `*`. |
| `act` | An action (for example `get`, `update`), an action group (for example `read`), or `*`. |
| `attr` | A key pattern, for resources that check individual keys. Defaults to `*` (all keys). |
| `effect` | `allow` (default) or `deny`. See [Deny policies](#deny-policies). |

Every user can read workspaces, so that workspace listings work. This rule is
part of the seed data.

### Roles

A role grant assigns a user to a role within a domain. A grant at the
organisation domain applies to every workspace in that organisation. Creating
an organisation grants its `admin_email` the `admin` role at `{org_id}_*`.

The seed data (`casbin.sql`) defines `admin` (everything), `reader` (every
`read` action), and a `<resource>_reader` role for each resource.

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

| Syntax | Matches |
|---|---|
| `*` | Any sequence of characters, including `.` and `/`. |
| `?` | Any single character. |
| `[abc]`, `[a-z]`, `[!abc]` | One character from (or not from) the set. |
| `{a,b}` | Either alternative. |

To match a special character literally, put it in brackets: `[[]` matches `[`.
Creating a policy with an invalid pattern (for example `hidden[`) is rejected
with `400`. A stored policy with an invalid pattern matches no key.

Requests are checked twice:

1. The middleware checks the request with key `*`. It passes if the user could
   be allowed on any key.
2. The handler then checks each key the request touches.

## How a request is decided

An allow policy applies to a request when all of these match:

- **Domain:** the policy is defined at the request's domain, its
  organisation, or `*`.
- **Subject:** the policy names the user, or a role the user holds at the
  request's domain, its organisation, or the policy's domain.
- **Resource:** the same resource, or `*`.
- **Action:** the same action, `*`, or an action group that contains the
  action.
- **Key:** the policy's key pattern matches the key, or either side is `*`.

If no deny policy matches the request, it is allowed when at least one allow
policy applies.

## Deny policies

A deny policy uses the same fields as an allow policy, with
`effect: "deny"`. It takes away access that an allow policy would otherwise
give.

### Higher levels win

When a deny policy matches, levels are checked from the top: `*`, then
`{org_id}_*`, then `{org_id}_{workspace}`. At each level:

1. If a deny policy defined at this level matches, the request is **denied**.
2. Otherwise, if an allow applies at this level, the request is **allowed**.
3. Otherwise, the next level down is checked.

The level of an allow is the more specific of the policy's domain and the
domain of the role grant it relies on. For example, a `*` policy reached
through a role granted at `acme_app` counts at `acme_app`.

The result is that **a deny overrides grants made at its level or below, but
never grants made at a higher level.** A workspace admin cannot lock out an
organisation admin. An organisation admin can take away access that a
workspace admin granted.

Example, for a request in workspace `acme_app`:

| Allow | Deny | Result |
|---|---|---|
| `reader` role granted at `acme_app` | `reader` cannot read `config` at `acme_*` | Denied: the deny is higher. |
| `reader` role granted at `acme_*` | `reader` cannot read `dimension` at `acme_app` | Allowed: the grant is higher. |
| `admin` role granted at `acme_*` | `admin` cannot use `secret` at `acme_app` | Allowed: the grant is higher. |
| `admin` role granted at `acme_app` | `admin` cannot use `secret` at `acme_app` | Denied: same level, deny wins. |

A deny defined in one workspace or organisation has no effect elsewhere.

A request that a deny blocks gets a `403` that says so: `This action is
blocked by a deny rule.`, or ``Access to `<key>` is blocked by a deny rule.``
for a key-scoped deny. A request that no policy allows gets `You are not
authorized to perform this action.`

### Key-scoped denies

- A deny with a key pattern (for example `attr: "hidden.*"`) only blocks the
  keys that match it. It never blocks the middleware's `*` check, so the user
  can still work with other keys.
- A deny with `attr: "*"` blocks the whole action.

### Turning deny policies off

Deny policies are on by default with Casbin. Set `AUTH_Z_DENY_POLICIES=false`
to reject new deny policies and hide the **Deny rules** section of the
Authorization page. Deny policies already stored are still enforced.

## Policy API

The same endpoints are available at three scopes. The domain comes from the
scope and the request headers:

| Scope | Base path | Headers | Domain |
|---|---|---|---|
| Admin | `/authz/admin/casbin` | none | `*` |
| Organisation | `/authz/org/casbin` | `x-org-id` | `{org_id}_*` |
| Workspace | `/authz/workspace/casbin` | `x-org-id`, `x-workspace` | `{org_id}_{workspace}` |

| Endpoint | Method | Body | Response |
|---|---|---|---|
| `/policy` | GET | | Policies that apply in this domain, including ones defined at higher levels: `[{ "sub", "domain", "obj", "act", "attr", "effect" }]` |
| `/policy` | POST | `{ "sub", "obj", "act", "attr"?, "effect"? }` | `{ "message" }`. 400 if `effect` is `deny` and deny policies are turned off, or if `attr` is not a valid pattern. |
| `/policy` | DELETE | `{ "sub", "obj", "act", "attr"?, "effect"? }` | `{ "message" }`. Removes only the policy with the given effect. |
| `/roles` | GET, POST, DELETE | `{ "user", "role" }` | Role grants in this domain. |
| `/domain-action-groups` | GET, POST, DELETE | `{ "resource", "action", "action_group" }` | Organisation and workspace scopes only. |
| `/action-groups` | GET, POST, DELETE | `{ "resource", "action", "action_group" }` | Admin scope only. |
| `/resource-action-map` | GET | | Resources with their actions and action groups. |

Example: stop the `analyst` role from updating hidden default configs in one
workspace:

```bash
curl -X POST "$HOST/authz/workspace/casbin/policy" \
  -H "Authorization: Bearer $TOKEN" \
  -H "x-org-id: acme" -H "x-workspace: app" \
  -H "Content-Type: application/json" \
  -d '{"sub": "analyst", "obj": "default_config", "act": "update", "attr": "hidden.*", "effect": "deny"}'
```

## Propagation

Each instance reloads policies from the database when it handles a request
more than `CASBIN_POLICY_REFRESH_INTERVAL` seconds after its last reload. A
change made through one instance can take that long to apply on the others.
