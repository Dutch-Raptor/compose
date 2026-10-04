# E0002: Assignments are not allowed in expression contexts

> Assignment examples below validate grammar only. Invalid targets are rejected before execution.

Assignments like `x = y` are **statements**, not expressions. They cannot be used in places where an expression is expected.
- ✅ If you meant to compare, use `x == y`.
- ✅ If you meant to assign, wrap it in a block: `{ x = y }`.

---

### Example of erroneous code

```text
# let x = 1; let a = 2;
let f = x = a;
```

```text
// Invalid assignment targets are rejected by static checking.
```

---

### Explanation

Assignment (`x = a`) evaluates to the unit type `()` and **cannot be used where a value is expected**. This includes:

* return values in closures or functions,
* `if` and `while` conditions,
* or anywhere an actual value is needed.

This helps avoid common mistakes, such as confusing assignment with comparison:

```text
if (a = b) {  } // probably meant `a == b`
```

---

### Fixes

#### ✅ If you meant to compare:

```compose stage(parse)
# let x = 1; let a = 2;
let f = x == a;
```

#### ✅ If you meant to assign a value:

```compose stage(parse)
# let mut x = 1; let a = 2;
let f = { x = a; };
```

#### ✅ Or use `let` for rebinding the variable:

```compose stage(parse)
# let mut x = 1; let a = 2;
let f = { let x = a; x; };
```