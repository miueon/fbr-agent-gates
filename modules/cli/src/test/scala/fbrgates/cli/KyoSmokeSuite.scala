package fbrgates.cli

import kyo.*

class KyoSmokeSuite extends munit.FunSuite:

  test("a trivial Kyo Sync program runs"):
    import AllowUnsafe.embrace.danger
    val program = Sync.defer(21 * 2)
    assertEquals(Sync.Unsafe.evalOrThrow(program), 42)
