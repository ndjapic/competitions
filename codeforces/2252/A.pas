program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections, math;
var
	notc, tci, n, i, a, c, a0, c0, ans: int32;
	d: tdictionary<int32, int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);

		d := tdictionary<int32, int32>.create;

		c0 := 0;
		ans := 0;
		for i := 1 to n do begin
			read(a);
			inc(ans, a);
			if not d.trygetvalue(a, c) then c := 0;
			inc(c);
			d.addorsetvalue(a, c);
			if c0 < c then begin
				a0 := a;
				c0 := c;
			end;
		end;
		readln;

		writeln(ans - max(0, c0 - (n-c0+2) ) * a0);
		d.free;

	end;
end.
