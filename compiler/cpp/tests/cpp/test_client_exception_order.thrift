exception Oops {
  1: string why
}

service Svc {
  i32 get() throws (1: Oops oops)
  list<i32> items() throws (1: Oops oops)
  void ping() throws (1: Oops oops)
}
