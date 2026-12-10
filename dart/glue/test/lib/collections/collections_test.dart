import 'dart:math';

import 'package:glue/lib/collections.dart';
import 'package:glue/lib/data.dart';
import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/builtin/quote.dart';
import 'package:glue/src/lib/collections/value.dart';
import 'package:test/test.dart';

final collectionEnv = fromList([
  ('quote', quote),
  ...dataModule.definitions.map((entry) => (entry.$1, entry.$2.value)),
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

Ir invoke(Ir function, List<Ir> args) => runEvalSimple(
  apply(function, args.map((arg) => IrList([IrSymbol('quote'), arg])).toList()),
  collectionEnv,
).match((error) => throw StateError('$error'), (result) => result.$1);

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
      expect(to<CollectionMap>(emptyCollection('empty-map')), CollectionMap());
      expect(to<CollectionSet>(emptyCollection('empty-set')), CollectionSet());
    });

    property('partial applications can be reused across collections', (random) {
      final k = key(random);
      final v = key(random);
      final emptyMap = emptyCollection('empty-map');
      final emptySet = emptyCollection('empty-set');
      final putKey = call('put', [k]);
      final putValue = invoke(putKey, [v]);
      final getKey = call('get', [k]);
      final hasKey = call('contains?', [k]);
      final removeKey = call('remove', [k]);
      final addKey = call('add', [k]);
      final first = invoke(putValue, [emptyMap]);
      final second = invoke(putValue, [first]);
      final set = invoke(addKey, [emptySet]);
      expect(invoke(getKey, [second]), v);
      expect(invoke(hasKey, [set]), IrBool(true));
      expect(invoke(hasKey, [emptyMap]), IrBool(false));
      for (final c in [
        emptyMap,
        emptySet,
        invoke(removeKey, [first]),
        invoke(removeKey, [set]),
      ]) {
        expect(call('size', [c]), IrInteger(0));
      }
    });

    test(
      'partially applies incoming maps and exclusions before the target',
      () {
        final incoming = makeMap([(IrInteger(1), IrString('new'))]);
        final target = makeMap([
          (IrInteger(1), IrString('old')),
          (IrInteger(2), IrString('keep')),
        ]);
        final merged = invoke(call('merge', [incoming]), [target]);
        expect(call('get', [IrInteger(1), merged]), IrString('new'));
        expect(call('get', [IrInteger(2), merged]), IrString('keep'));
        final exclusions = makeSet([IrInteger(1)]);
        final set = makeSet([IrInteger(1), IrInteger(2)]);
        final remaining = invoke(call('difference', [exclusions]), [set]);
        expect(call('elements', [remaining]), IrList([IrInteger(2)]));
      },
    );

    property('put/get/remove preserve the original map', (random) {
      final k = key(random);
      final v = key(random);
      final original = emptyCollection('empty-map');
      final updated = call('put', [k, v, original]);
      final removed = call('remove', [k, updated]);
      expect(call('get', [copyKey(k), updated]), v);
      expect(call('contains?', [k, updated]), IrBool(true));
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
      expect(call('get', [k, rebuilt]), last);
      expect(call('size', [rebuilt]), IrInteger(1));
    });

    property('merge combines entries and gives the incoming map precedence', (
      random,
    ) {
      final k = key(random);
      final a = key(random);
      final b = key(random);
      final left = makeMap([(k, a)]);
      final right = makeMap([(k, b), (IrString('right-only'), b)]);
      final merged = call('merge', [right, left]);
      expect(call('get', [k, merged]), b);
      expect(call('get', [IrString('right-only'), merged]), b);
      expect(call('get', [k, left]), a);
    });

    property('set add is idempotent and updates preserve earlier values', (
      random,
    ) {
      final k = key(random);
      final original = emptyCollection('empty-set');
      final added = call('add', [k, original]);
      final again = call('add', [copyKey(k), added]);
      final removed = call('remove', [k, again]);
      expect(call('contains?', [k, again]), IrBool(true));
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
        final actual = to<CollectionSet>(
          call(name, name == 'difference' ? [b, a] : [a, b]),
        )!;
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
      expect(to<CollectionSet>(rebuilt), to<CollectionSet>(original));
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
          copy,
          makeMap([(k, IrInteger(42))]),
        ]),
        IrInteger(42),
      );
    });

    test('Void keys and values, missing keys, conversion and clear', () {
      const v = IrVoid();
      final m = makeMap([(v, v)]);
      final s = makeSet([v]);
      expect(call('contains?', [v, m]), IrBool(true));
      expect(call('contains?', [IrInteger(99), m]), IrBool(false));
      expect(call('get', [IrInteger(99), m]), v);
      expect(call('keys', [m]), IrList([v]));
      expect(call('values', [m]), IrList([v]));
      expect(call('elements', [s]), IrList([v]));
      for (final c in [m, s]) {
        expect(
          call('size', [
            call('remove', [IrInteger(99), c]),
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
            k,
            makeMap([(k, IrInteger(1))]),
          ]),
          IrInteger(1),
        );
        expect(
          call('contains?', [
            k,
            makeSet([k]),
          ]),
          IrBool(true),
        );
      }
      expect(
        call('contains?', [
          IrNativeValue(hostValue(42)),
          makeSet([keys.first]),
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
      rejects('get', [const IrVoid(), s]);
      rejects('add', [const IrVoid(), m]);
      rejects('union', [s, m]);
      rejects('merge', [s, m]);
      rejects('size', [IrNativeValue(hostValue(42))]);
    });
  });
}
