package com.evolutiongaming.catshelper

import cats.Id
import cats.arrow.FunctionK
import cats.effect.IO
import cats.effect.unsafe.IORuntime

import scala.concurrent.TimeoutException
import scala.concurrent.duration._
import scala.util.{Failure, Success, Try}

trait ToTry[F[_]] {

  def apply[A](fa: F[A]): Try[A]
}

object ToTry {

  def apply[F[_]](
    implicit
    F: ToTry[F],
  ): ToTry[F] = F

  def summon[F[_]](
    implicit
    F: ToTry[F],
  ): ToTry[F] = F

  def functionK[F[_]: ToTry]: FunctionK[F, Try] = new FunctionK[F, Try] {

    def apply[A](fa: F[A]): Try[A] = ToTry.summon[F].apply(fa)
  }

  /**
   * Please think twice before using this, ideally you should not have toTry in your `pure` code
   * base!
   *
   * @param timeout
   *   how long the calling thread waits, counted from the first async boundary. Everything before
   *   that runs on the calling thread and has no timeout. On timeout, cancellation is requested and
   *   `Failure(TimeoutException)` is returned at once. Finalizers and uncancelable regions may
   *   still be running in the background, and may still hold locks or other resources.
   */
  def ioToTry(
    timeout: FiniteDuration,
  )(implicit
    runtime: IORuntime,
  ): ToTry[IO] = new ToTry[IO] {

    def apply[A](fa: IO[A]) = {

      def error: Try[A] = Failure[A](new TimeoutException(timeout.toString()))

      for {
        a <- Try {
          fa.syncStep(Int.MaxValue).unsafeRunSync() match {
            case Left(computation) =>
              computation.unsafeRunTimed(timeout)
            case Right(value) =>
              Some(value)
          }
        }
        a <- a.fold(error) { a => Success(a) }
      } yield a
    }
  }

  implicit def ioToTry(
    implicit
    ioRuntime: IORuntime,
  ): ToTry[IO] = ioToTry(1.minute)

  implicit val idToTry: ToTry[Id] = new ToTry[Id] {
    def apply[A](fa: Id[A]): Try[A] = Success(fa)
  }

  implicit val tryToTry: ToTry[Try] = new ToTry[Try] {
    def apply[A](fa: Try[A]) = fa
  }
}
