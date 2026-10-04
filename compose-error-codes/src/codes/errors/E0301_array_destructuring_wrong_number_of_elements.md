## E0301: Array destructuring pattern did not fit array length


> These are historical runtime examples. The current parser/static checker rejects
> the affected constructs before execution; these illustrative blocks are not executable tests.

This error occurs when an array destructuring pattern does not match the number of elements in the array.

Array destructuring in Compose requires that:

1. If the pattern **does not use `..`**, the number of bindings must exactly match the array’s length.
2. If the pattern **uses a `..` (rest) binding**, the array must have **at least as many elements as the non-rest bindings**.

Violating these rules results in a **length mismatch error**.

---

#### **Too many elements in the array, pattern without `..`**

```text
let [a, b] = [1, 2, 3];
```

```text
// Runtime diagnostic unavailable: the source is rejected before execution.
```

* Pattern binds 2 elements.
* Array has 3 elements.
* **Error**: the pattern does not account for all elements.

**Fix:** Use `..` to ignore or capture the remaining elements:

```text
let [a, b, ..] = [1, 2, 3];       // ignore remaining
let [a, b, ..rest] = [1, 2, 3];   // capture remaining
```

---

#### **Case 2: Too few elements in the array, pattern without `..`**

```text
let [a, b, c] = [1, 2];
```

```text
// Runtime diagnostic unavailable: the source is rejected before execution.
```

* Pattern binds 3 elements.
* Array has only 2 elements.
* **Error**: not enough elements to satisfy the pattern.

**Fix:** Provide an array with enough elements:

```text
let [a, b, c] = [1, 2, 3];  
```

---


#### **Case 4: Too few elements when using a `..name` binding**

```text
let [a, b, ..c] = [1];
```

```text
// Runtime diagnostic unavailable: the source is rejected before execution.
```

* Pattern requires 2 non-rest elements (`a` and `b`).
* Array has only 1 element.
* **Error**: not enough elements to bind all required non-rest values.

**Fix:** Ensure the array has at least as many elements as the non-rest bindings:

```text
let [a, b, ..c] = [1, 2];  
```

or reduce the number of non-rest bindings:

```text
let [a, ..c] = [1];  
```
