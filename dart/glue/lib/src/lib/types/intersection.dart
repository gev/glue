import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir intersection = IrNativeFunc(intersectionImpl);

Eval<Ir> intersectionImpl(Ir t) => binary(Intersection.new, t);
