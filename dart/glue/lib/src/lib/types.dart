import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/complement.dart';
import 'package:glue/src/lib/types/construct.dart';
import 'package:glue/src/lib/types/difference.dart';
import 'package:glue/src/lib/types/intersection.dart';
import 'package:glue/src/lib/types/list.dart';
import 'package:glue/src/lib/types/match.dart';
import 'package:glue/src/lib/types/type.dart';
import 'package:glue/src/lib/types/union.dart';
import 'package:glue/src/lib/types/valid.dart';
import 'package:glue/src/lib/types/value.dart';
import 'package:glue/src/module.dart';

Predicate _primitive<T extends Ir>() => Predicate((x) => Eval.pure(x is T));

final _integer = _primitive<IrInteger>();
final _float = _primitive<IrFloat>();

final ModuleInfo typesModule = nativeModule('types', [
  ('type', declare),
  ('valid?', valid),
  ('construct', construct),
  ('match', match),
  ('union', union),
  ('intersection', intersection),
  ('difference', difference),
  ('complement', complement),
  ('Any', wrap(any)),
  ('Never', wrap(Predicate((_) => Eval.pure(false)))),
  ('Void', wrap(_primitive<IrVoid>())),
  ('Integer', wrap(_integer)),
  ('Float', wrap(_float)),
  ('Number', wrap(Union(_integer, _float))),
  ('String', wrap(_primitive<IrString>())),
  ('Bool', wrap(_primitive<IrBool>())),
  ('Symbol', wrap(_primitive<IrSymbol>())),
  ('List', list),
  ('Object', wrap(_primitive<IrObject>())),
]);
