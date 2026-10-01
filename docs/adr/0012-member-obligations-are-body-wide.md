# Member obligations are resolved body-wide

Every Compose body uses one progress-driven obligation process for member access whose
receiver type is not yet known. Obligations wake when committed inference changes make
their receivers more specific and resolution continues until no further progress is
possible; lambdas participate in this ordinary body inference rather than introducing a
special second pass. This supports inference from later requirements consistently while
avoiding repeated whole-body or whole-obligation rescans.
