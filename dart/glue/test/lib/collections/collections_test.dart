import 'dart:math';

import 'package:glue/lib/collections.dart';
import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/builtin/quote.dart';
import 'package:glue/src/lib/collections/value.dart';
import 'package:test/test.dart';

final collectionEnv = fromList([
  ('quote', quote),
  ...collectionsModule.definitions.map((entry) => (entry.$1, entry.$2.value)),
]);

Ir run(Ir expression) => runEvalSimple(
  eval(expression),
  collectionEnv,
).match((error) => throw StateError('$error'), (result) => result.$1);

Ir call(String name, List<Ir> args) => run(
  IrList([
    IrSymbol(name),
    ...args.map((arg) => IrList([IrSymbol('quote'), arg])),
  ]),
);

Ir makeMap(List<(Ir, Ir)> entries) => call('map-from-list', [
  IrList(entries.map((entry) => IrList([entry.$1, entry.$2])).toList()),
]);
Ir makeSet(List<Ir> values) => call('set-from-list', [IrList(values)]);
Ir emptyCollection(String name) => run(IrSymbol(name));

void rejects(String name, List<Ir> args) {
  final expression = IrList([
    IrSymbol(name),
    ...args.map((arg) => IrList([IrSymbol('quote'), arg])),
  ]);
  expect(runEvalSimple(eval(expression), collectionEnv).isLeft, isTrue);
}

Ir key(Random random, [int depth = 2]) {
  final n = random.nextInt(50);
  return switch (random.nextInt(depth > 0 ? 9 : 7)) {
    0 => IrInteger(n),
    1 => IrFloat(n / 3),
    2 => IrString('key-$n'),
    3 => IrSymbol('symbol-$n'),
    4 => IrBool(n.isEven),
    5 => const IrVoid(),
    6 => IrDottedSymbol('root.field$n'),
    7 => IrList([key(random, depth - 1), key(random, depth - 1)]),
    _ => IrObject({'key': key(random, depth - 1), 'other': IrInteger(n)}),
  };
}

Ir copyKey(Ir value) => switch (value) {
  IrInteger(:final value) => IrInteger(value),
  IrFloat(:final value) => IrFloat(value == 0 ? -value : value),
  IrString(:final value) => IrString(value),
  IrSymbol(:final value) => IrSymbol(value),
  IrDottedSymbol(:final value) => IrDottedSymbol(value),
  IrBool(:final value) => IrBool(value),
  IrVoid() => const IrVoid(),
  IrList(:final elements) => IrList(elements.map(copyKey).toList()),
  IrObject(:final properties) => IrObject(
    Map.fromEntries(
      properties.entries.toList().reversed.map(
        (e) => MapEntry(e.key, copyKey(e.value)),
      ),
    ),
  ),
  _ => value,
};

void property(String description, void Function(Random) check) {
  test('$description (100 generated cases, seed 47291)', () {
    final random = Random(47291);
    for (var i = 0; i < 100; i++) {
      check(random);
    }
  });
}

void main() {
  group('ffi.collections', () {
    test('exports evaluable empty constructors without shadowing list map', () {
      expect(collectionsModule.exports, isNot(contains('map')));
      expect(collectionsModule.exports, isNot(contains('set')));
      for (final name in ['empty-map', 'empty-set']) {
        final definition = collectionsModule.definitions
            .singleWhere((e) => e.$1 == name)
            .$2
            .value;
        expect(definition, isA<IrEvaluable>());
        expect(call('size', [emptyCollection(name)]), IrInteger(0));
        expect(call('size', [call(name, [])]), IrInteger(0));
      }
      expect(extractMap(emptyCollection('empty-map')), CollectionMap());
      expect(extractSet(emptyCollection('empty-set')), CollectionSet());
    });

    property('put/get/remove preserve the original map', (random) {
      final k = key(random);
      final v = key(random);
      final original = emptyCollection('empty-map');
      final updated = call('put', [original, k, v]);
      final removed = call('remove', [updated, k]);
      expect(call('get', [updated, copyKey(k)]), v);
      expect(call('contains?', [updated, k]), IrBool(true));
      expect(call('size', [original]), IrInteger(0));
      expect(call('size', [removed]), IrInteger(0));
      expect(call('size', [emptyCollection('empty-map')]), IrInteger(0));
    });

    property('map entries round-trip and later duplicate keys win', (random) {
      final k = key(random);
      final first = key(random);
      final last = key(random);
      final m = makeMap([(k, first), (copyKey(k), last)]);
      final rebuilt = call('map-from-list', [
        call('entries', [m]),
      ]);
      expect(call('get', [rebuilt, k]), last);
      expect(call('size', [rebuilt]), IrInteger(1));
    });

    property('merge combines entries and gives the right map precedence', (
      random,
    ) {
      final k = key(random);
      final a = key(random);
      final b = key(random);
      final left = makeMap([(k, a)]);
      final right = makeMap([(k, b), (IrString('right-only'), b)]);
      final merged = call('merge', [left, right]);
      expect(call('get', [merged, k]), b);
      expect(call('get', [merged, IrString('right-only')]), b);
      expect(call('get', [left, k]), a);
    });

    property('set add is idempotent and updates preserve earlier values', (
      random,
    ) {
      final k = key(random);
      final original = emptyCollection('empty-set');
      final added = call('add', [original, k]);
      final again = call('add', [added, copyKey(k)]);
      final removed = call('remove', [again, k]);
      expect(call('contains?', [again, k]), IrBool(true));
      expect(call('size', [again]), IrInteger(1));
      expect(call('size', [removed]), IrInteger(0));
      expect(call('size', [original]), IrInteger(0));
      expect(call('size', [emptyCollection('empty-set')]), IrInteger(0));
    });

    property('set algebra matches the native integer model', (random) {
      final xs = List.generate(
        random.nextInt(30),
        (_) => random.nextInt(20),
      ).toSet();
      final ys = List.generate(
        random.nextInt(30),
        (_) => random.nextInt(20),
      ).toSet();
      final a = makeSet(xs.map(IrInteger.new).toList());
      final b = makeSet(ys.map(IrInteger.new).toList());
      for (final (name, expected) in [
        ('union', xs.union(ys)),
        ('intersection', xs.intersection(ys)),
        ('difference', xs.difference(ys)),
      ]) {
        final actual = extractSet(call(name, [a, b]))!;
        expect(actual.toSet(), expected.map(IrInteger.new).toSet());
      }
      expect(call('subset?', [a, b]), IrBool(ys.containsAll(xs)));
    });

    property('set elements round-trip', (random) {
      final values = List.generate(15, (_) => key(random));
      final original = makeSet(values);
      final rebuilt = call('set-from-list', [
        call('elements', [original]),
      ]);
      expect(extractSet(rebuilt), extractSet(original));
    });

    property('equal structural keys hash equally and find the same entry', (
      random,
    ) {
      final k = key(random);
      final copy = copyKey(k);
      expect(copy, k);
      expect(copy.hashCode, k.hashCode);
      expect(
        call('get', [
          makeMap([(k, IrInteger(42))]),
          copy,
        ]),
        IrInteger(42),
      );
    });

    test('Void keys and values, missing keys, conversion and clear', () {
      const v = IrVoid();
      final m = makeMap([(v, v)]);
      final s = makeSet([v]);
      expect(call('contains?', [m, v]), IrBool(true));
      expect(call('contains?', [m, IrInteger(99)]), IrBool(false));
      expect(call('get', [m, IrInteger(99)]), v);
      expect(call('keys', [m]), IrList([v]));
      expect(call('values', [m]), IrList([v]));
      expect(call('elements', [s]), IrList([v]));
      for (final c in [m, s]) {
        expect(
          call('size', [
            call('remove', [c, IrInteger(99)]),
          ]),
          IrInteger(1),
        );
        expect(
          call('empty?', [
            call('clear', [c]),
          ]),
          IrBool(true),
        );
        expect(call('size', [c]), IrInteger(1));
      }
    });

    test('opaque keys use Dart equality and identity', () {
      final keys = <Ir>[
        IrNativeValue(hostValue(42)),
        IrNativeFunc((value) => Eval.pure(value)),
        IrSpecial((_) => Eval.pure(const IrVoid())),
        IrEvaluable(() => Eval.pure(const IrVoid())),
        IrClosure([], [], emptyEnv()),
      ];
      for (final k in keys) {
        expect(
          call('get', [
            makeMap([(k, IrInteger(1))]),
            k,
          ]),
          IrInteger(1),
        );
        expect(
          call('contains?', [
            makeSet([k]),
            k,
          ]),
          IrBool(true),
        );
      }
      expect(
        call('contains?', [
          makeSet([keys.first]),
          IrNativeValue(hostValue(42)),
        ]),
        IrBool(true),
      );
    });

    test('signed zero hashes and deduplicates consistently', () {
      expect(IrFloat(0).hashCode, IrFloat(-0.0).hashCode);
      expect(
        call('size', [
          makeSet([IrFloat(0), IrFloat(-0.0)]),
        ]),
        IrInteger(1),
      );
    });

    test('rejects malformed entries and wrong collection kinds', () {
      final m = emptyCollection('empty-map');
      final s = emptyCollection('empty-set');
      for (final entry in [
        IrInteger(1),
        IrList([]),
        IrList([IrInteger(1)]),
        IrList([IrInteger(1), IrInteger(2), IrInteger(3)]),
      ]) {
        rejects('map-from-list', [
          IrList([entry]),
        ]);
      }
      rejects('map-from-list', [const IrVoid()]);
      rejects('set-from-list', [const IrVoid()]);
      rejects('get', [s, const IrVoid()]);
      rejects('add', [m, const IrVoid()]);
      rejects('union', [s, m]);
      rejects('merge', [m, s]);
      rejects('size', [IrNativeValue(hostValue(42))]);
    });
  });
}
