package de.dnpm.dip.similarity.dip


import java.nio.file.{
  Files,
  Path
}
import java.nio.file.attribute.PosixFilePermissions
import org.scalatest.Assertion
import org.scalatest.matchers.must.Matchers._


object AuditTestPermissions
{

  def supportsPosix(
    path: Path
  ): Boolean =
    Files.getFileStore(path).supportsFileAttributeView("posix")


  def check(
    path: Path,
    permissions: String
  ): Assertion =
    Files.getPosixFilePermissions(path) mustBe PosixFilePermissions.fromString(permissions)


  def withoutWrite[A](
    path: Path
  )(
    run: => A
  ): A = {
    val permissions = Files.getPosixFilePermissions(path)
    try {
      Files.setPosixFilePermissions(path,PosixFilePermissions.fromString("r-x------")): Unit
      run
    } finally {
      Files.setPosixFilePermissions(path,permissions): Unit
    }
  }

}
