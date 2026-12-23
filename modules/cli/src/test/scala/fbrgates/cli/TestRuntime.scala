package fbrgates.cli
import kyo.*

object TestRuntime:

  def runSync[A](effect: A < Sync): A =
    import AllowUnsafe.embrace.danger
    KyoApp.Unsafe.runAndBlock(Duration.Infinity)(effect) match
      case Result.Success(a) => a
      case Result.Failure(t) => throw t
      case Result.Panic(t)   => throw t

  def runAsync[A](effect: A < Async): A =
    import AllowUnsafe.embrace.danger
    KyoApp.Unsafe.runAndBlock(Duration.Infinity)(effect) match
      case Result.Success(a) => a
      case Result.Failure(t) => throw t
      case Result.Panic(t)   => throw t
