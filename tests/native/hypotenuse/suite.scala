package nativemain

// The suite `NativeMain` runs in the native binary of hypotenuse's tests.
private[nativemain] def suite: probably.Suite[?] = hypotenuse.Tests
