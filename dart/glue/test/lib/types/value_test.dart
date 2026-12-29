import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  test('requires an exact record shape and validates every field', () {
    final record = wrap(RecordSchema({'x': run(schemaOf(one))}));
    const x = IrInteger(1);
    expect(
      membership(record, [
        IrObject({'x': x}),
        IrObject({}),
        IrObject({'x': x, 'y': x}),
        IrObject({'y': x}),
        IrObject({'x': const IrVoid()}),
        x,
      ]),
      [true, false, false, false, false, false],
    );
  });

  test('predicates receive symbols and lists as data', () {
    const symbol = IrSymbol('unbound');
    for (final value in [
      symbol,
      IrList([symbol, const IrVoid()]),
    ]) {
      final f = IrNativeFunc((x) => Eval.pure(IrBool(x == value)));
      expect(run(testPredicate(f, value)), isTrue);
    }
  });

  test('rejects non-boolean predicate results', () {
    rejects(
      testPredicate(IrNativeFunc((x) => Eval.pure(x)), const IrInteger(1)),
    );
  });

  group('house with floors, rooms and devices', () {
    final number = Predicate((x) => Eval.pure(x is IrInteger || x is IrFloat));
    final lamp = RecordSchema({
      'kind': Choices(const [IrSymbol('lamp')]),
      'on': Choices(const [IrBool(true), IrBool(false)]),
    });
    final sensor = RecordSchema({
      'kind': Choices(const [IrSymbol('sensor')]),
      'samples': ListOf(number),
    });
    final room = RecordSchema({'devices': ListOf(Union(lamp, sensor))});
    final floor = RecordSchema({'rooms': ListOf(room)});
    final house = RecordSchema({'floors': ListOf(floor)});

    Ir probe(Ir samples) =>
        IrObject({'kind': const IrSymbol('sensor'), 'samples': samples});

    bool check(Ir device) {
      final light = IrObject({
        'kind': const IrSymbol('lamp'),
        'on': const IrBool(false),
      });
      final rooms = IrList([
        IrObject({'devices': IrList([])}),
        IrObject({
          'devices': IrList([light, device]),
        }),
      ]);
      final floors = IrList([
        IrObject({'rooms': IrList([])}),
        IrObject({'rooms': rooms}),
      ]);
      return run(accepts(house, IrObject({'floors': floors})));
    }

    test('accepts mixed devices and empty rooms', () {
      expect(
        check(probe(IrList(const [IrInteger(20), IrFloat(21.5)]))),
        isTrue,
      );
    });

    test('rejects a bad final sample on the second floor', () {
      final samples = IrList(const [IrInteger(20), IrString('21.5')]);
      expect(check(probe(samples)), isFalse);
    });

    test('rejects a scalar instead of a list', () {
      expect(check(probe(const IrInteger(20))), isFalse);
    });

    test('rejects missing samples and fields of another device', () {
      const kind = IrSymbol('sensor');
      expect(check(IrObject({'kind': kind})), isFalse);
      expect(
        check(IrObject({'kind': kind, 'on': const IrBool(true)})),
        isFalse,
      );
    });
  });
}
