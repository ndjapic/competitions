program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	notc, tci, l0, r0, l, r: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function s(l, r: int32): int32;
begin
	result := (l+r) * (r-l+1) div 2;
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(notc);
	for tci := 1 to notc do begin

		readln(l0, r0);

		l := l0;
		r := r0;

		while (l < r) and (s(l, r) > r) do dec(r);
		while (l < r) and (s(l, r) < l) do inc(l);

		writeln(r0-r + l-l0);

	end;
end.
