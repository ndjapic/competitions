program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	l, n, c, i, p0, p1, w, battery: int32;
	mission: boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(l, n, c);

	p0 := 0;
	battery := c;
	mission := true;
	for i := 1 to n+1 do begin
		if i > n then begin
			p1 := l;
			w := 0;
		end else
			readln(p1, w);

		dec(battery, p1 - p0);
		mission := mission and (battery >= 0);
		inc(battery, w);
		battery := min(battery, c);
		p0 := p1;
	end;

	if not mission then battery := -1;
	writeln(battery);
end.
