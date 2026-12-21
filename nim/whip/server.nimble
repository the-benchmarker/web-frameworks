# Package

version = "0.1.0"
author = "Willyboar"
description = "Whip Implementation"
license = "MIT"

# Dependencies

requires "nim >= 1.0.0"
requires "whip >= 0.2 & <0.3"
# Whip 0.2 constructs Settings directly, leaving the address family unset
# with HTTPBeast 0.3 and newer.
requires "httpbeast == 0.2.2"
