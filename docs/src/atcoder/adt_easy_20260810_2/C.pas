program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, l, r, a: int8;
	fatigue: int32;
	s: char;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	l := 0;
	r := 0;
	fatigue := 0;

	for i := 1 to n do begin
		readln(a, s, s);
		case s of

			'L': begin
				if l > 0 then inc(fatigue, abs(l - a));
				l := a;
			end;

			'R': begin
				if r > 0 then inc(fatigue, abs(r - a));
				r := a;
			end;

		end;
	end;

	writeln(fatigue);
end.
