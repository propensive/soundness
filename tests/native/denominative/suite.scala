package nativemain

// The suite `NativeMain` runs in the native binary of denominative's tests.
private[nativemain] def suite: probably.Suite[?] = denominative.Tests
