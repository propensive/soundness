package nativemain

// The suite `NativeMain` runs in the native binary of imperial's tests.
private[nativemain] def suite: probably.Suite[?] = imperial.Tests
