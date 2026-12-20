program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	notc, tci, a, b, c, x, y: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(a, b);

		if a = b then
			c := -1
		else begin

			c := 1 shl 30;

			x := 1;
			while x*x <= a do begin
				if a mod x = 0 then begin
					y := a div x;
					if b mod x > 0 then c := min(c, x);
					if b mod y > 0 then c := min(c, y);
				end;
				inc(x);
			end;

			x := 1;
			while x*x <= b do begin
				if b mod x = 0 then begin
					y := b div x;
					if a mod x > 0 then c := min(c, x);
					if a mod y > 0 then c := min(c, y);
				end;
				inc(x);
			end;

		end;

		writeln(c);

	end;
end.
