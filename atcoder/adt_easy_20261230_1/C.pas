program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	x, d: int32;
	c: array [0 .. 9] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(x);

	for d := 0 to 9 do c[d] := 0;

	while x > 0 do begin
		inc(c[x mod 10]);
		x := x div 10;
	end;

	d := 1;
	while c[d] = 0 do inc(d);
	write(d);
	dec(c[d]);

	d := 0;
	while d < 10 do
		if c[d] > 0 then begin
			write(d);
			dec(c[d]);
		end else
			inc(d);
	writeln;
end.
