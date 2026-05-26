---
trigger: always_on
description: Usage of the Haskell Stack framework
---

Haskell Stack is a framework for managing Haskell projects. 

## Common Commands

- Build the project: `stack build`
- Run the project's test suite: `stack test`
- Run the project's executable: `stack run`

## Project Configuration

The file `package.yaml` defines the project configuration.

All dependencies are listed under the `dependencies` field in `package.yaml`. 

To add a new dependency to the project, add its package name to the `dependencies` list in `package.yaml`.
