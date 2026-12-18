<?php
class Foo {
  //ERROR: match
  public function test1() {
  }

  private function test2() {
  }

  protected function test3() {
  }

  //ERROR: match
  function test4() {
  }
}
