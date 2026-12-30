namespace cpp test.service_helpers

struct Payload {
  1: required string name;
}

exception Oops {
  1: string why;
}

typedef list cpp_type "CustomList" <i32> CustomList
typedef string (cpp.type = "CustomString") CustomString

service HelperService {
  Payload echo(1: Payload p, 2: list<string> names, 3: string text) throws (1: Oops oops);
  void ping(1: i32 n, 2: i32 rhs);
  oneway void fire(1: string text);
  CustomList convert(1: CustomList items, 2: i32 n);
  void nest(1: map<string, list<CustomList>> nested);
  void label(1: CustomString text);
}
