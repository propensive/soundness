package nativemain

// The suite `NativeMain` runs in the native binary of monotonous's tests.
private[nativemain] def suite: probably.Suite[?] = monotonous.Tests
