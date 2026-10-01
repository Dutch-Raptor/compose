# Package coherence and module privacy

The module-completion milestone moves interface coherence from a source file to
the Compose package: owning the interface or target anywhere in the package
permits an implementation in another module. Inherent implementations remain
restricted to the class's defining module, and private fields/methods/items are
accessible in that module and its descendants. This separates package-wide
implementation ownership from module-level encapsulation without treating a file
boundary as a package boundary.
