import 'package:glue/lib/bool.dart';
import 'package:glue/lib/builtin.dart';
import 'package:glue/lib/list.dart';
import 'package:glue/lib/math/arithmetic.dart';
import 'package:glue/lib/types.dart';
import 'package:glue/src/compile.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/module.dart';
import 'package:glue/src/parse.dart';
import 'package:test/test.dart';

Ir evaluate(String source) {
  final env = envFromModules([
    builtinModule,
    boolModule,
    arithmeticModule,
    listModule,
    typesModule,
  ]);
  final ast = parseGlue(source).match((e) => fail('$e'), (ast) => ast);
  return runEvalSimple(
    eval(compile(ast)),
    env,
  ).match((e) => fail('$e'), (result) => result.$1);
}

void main() {
  const yes = IrBool(true);
  const no = IrBool(false);

  test('uses a predicate defined in Glue with filter', () {
    expect(
      evaluate('''
      (do (def (even? x) (== (% x 2) 0))
          (type Even even?)
          (filter (valid? Even) (1 2 3 4)))
    '''),
      IrList(const [IrInteger(2), IrInteger(4)]),
    );
  });

  test('matches computed types with captured parameters', () {
    expect(
      evaluate('''
      (do (def (divisible-by n x) (== (% x n) 0))
          (type (Divisible n) (divisible-by n))
          (match 9 ((Divisible 2) 2) ((Divisible 3) 3) (_ 0)))
    '''),
      const IrInteger(3),
    );
  });

  test('constructs and destructures a record with quoted alternatives', () {
    expect(
      evaluate('''
      (do (type Color 'red 'blue)
          (type House (:color Color :id Integer))
          (def h (construct House (:color 'red :id 42)))
          (match h ((House :color 'red :id ?id) ?id) (_ 0)))
    '''),
      const IrInteger(42),
    );
  });

  test('restores outer bindings after a match', () {
    expect(
      evaluate('''
      (do (def ?id 7)
          (match (:id 42) ((Object :id ?id) ?id))
          ?id)
    '''),
      const IrInteger(7),
    );
  });

  test('passes a type through a function and returns a new type', () {
    expect(
      evaluate('''
      (do (def (except t) (difference Any t))
          (type T (intersection (except Number) (union Symbol Never)))
          (valid? T 'red))
    '''),
      yes,
    );
  });

  test('passes quoted symbols to a predicate', () {
    expect(
      evaluate('''
      (do (def (red? x) (== x 'red)) (type Red red?) (valid? Red 'red))
    '''),
      yes,
    );
  });

  test('distinguishes Void from Never', () {
    expect(
      evaluate('''
      (list (valid? Void void) (valid? Never void) (valid? Void 0))
    '''),
      IrList([yes, no, no]),
    );
  });

  test('uses Number in type algebra', () {
    expect(
      evaluate('''
      (filter (valid? (difference Number Integer)) (list 1 1.5 void))
    '''),
      IrList(const [IrFloat(1.5)]),
    );
  });

  test('matches false as Bool', () {
    expect(
      evaluate('''
      (list (valid? Bool true) (valid? Bool false) (match false (Bool 1) (_ 0)))
    '''),
      IrList(const [yes, yes, IrInteger(1)]),
    );
  });

  test('checks lists of computed types', () {
    expect(
      evaluate('''
      (do (type Colors (List (union Symbol String)))
          (list (valid? Colors (list 'red 'blue))
                (valid? Colors (list 'red 1))))
    '''),
      IrList([yes, no]),
    );
  });

  test('matches nested numeric lists', () {
    expect(
      evaluate('''
      (do (type Matrix (List (List Number)))
          (match (list (1 2.5) ()) (Matrix true) (_ false)))
    '''),
      yes,
    );
  });

  test('distinguishes empty and heterogeneous lists', () {
    expect(
      evaluate('''
      (list (valid? (List Never) ()) (valid? (List Never) (1))
            (valid? (List Any) (list 1 'red)))
    '''),
      IrList([yes, no, yes]),
    );
  });

  test('checks matrix dimensions supplied at runtime', () {
    expect(
      evaluate('''
      (do (def (has-length n xs) (== (length xs) n))
          (type (Vector n t) (intersection (List t) (has-length n)))
          (type (Matrix m n t) (Vector m (Vector n t)))
          (def n 3)
          (type Grid (Matrix n n Number))
          (list (valid? Grid ((1 0 0) (0 1 0) (0 0 1)))
                (valid? Grid ((1 0 0) (0 1) (0 0 1)))))
    '''),
      IrList([yes, no]),
    );
  });

  test('uses a field value to constrain another field', () {
    expect(
      evaluate('''
      (do (def (has-length n xs) (== (length xs) n))
          (type (Vector n t) (intersection (List t) (has-length n)))
          (type Shape (:count Integer :samples (List Number)))
          (def (consistent? p) (valid? (Vector p.count Number) p.samples))
          (type Packet (intersection Shape consistent?))
          (list (valid? Packet (:count 2 :samples (20 21.5)))
                (valid? Packet (:count 3 :samples (20 21.5)))))
    '''),
      IrList([yes, no]),
    );
  });

  test('validates the entire house before binding its name', () {
    expect(
      evaluate('''
      (do
        (type LampKind 'lamp)
        (type SensorKind 'sensor)
        (type Lamp (:kind LampKind :on Bool))
        (type Sensor (:kind SensorKind :samples (List Number)))
        (type Device (union Lamp Sensor))
        (type Room (:devices (List Device)))
        (type Floor (:rooms (List Room)))
        (type House (:name String :floors (List Floor)))
        (def (house samples)
          (:name "Oak" :floors (list
            (:rooms ())
            (:rooms (list
              (:devices ())
              (:devices (list (:kind 'lamp :on false)
                              (:kind 'sensor :samples samples))))))))
        (def good (house (20 21.5)))
        (def bad (house (20 "21.5")))
        (def (identify h) (match h ((House :name ?name) ?name) (_ void)))
        (list (valid? House good) (valid? House bad) (identify good) (identify bad)))
    '''),
      IrList(const [yes, no, IrString('Oak'), IrVoid()]),
    );
  });
}
