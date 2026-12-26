program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	N = 9;
	ALL = (2 shl N) - 2;
var
	i, j, x, y, seen: int32;
	ans: boolean;
	a: array [1 .. N, 1 .. N] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	for i := 1 to N do begin
		for j := 1 to N do read(a[i, j]);
		readln;
	end;

	ans := true;

	for i := 1 to N do begin
		seen := 0;
		for j := 1 to N do seen := seen or (1 shl a[i, j]);
		ans := ans and (seen = ALL);
	end;

	for j := 1 to N do begin
		seen := 0;
		for i := 1 to N do seen := seen or (1 shl a[i, j]);
		ans := ans and (seen = ALL);
	end;

	for x := 1 to 3 do
		for y := 1 to 3 do begin
			seen := 0;
			for i := 3*x-2 to 3*x do
				for j := 3*y-2 to 3*y do
					seen := seen or (1 shl a[i, j]);
			ans := ans and (seen = ALL);
		end;

	if ans then
		writeln('Yes')
	else
		writeln('No');
end.
