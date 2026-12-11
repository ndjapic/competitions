program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #search #learn
var
	n, m, i, j: int8;
	found: boolean;
	t, u: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(t);
	readln(u);
	n := length(t);
	m := length(u);

	found := false;

	for i := m to n do
		if not found then begin
			found := true;
			for j := 1 to m do
				if found then
					found := (t[i-m+j] = '?') or (t[i-m+j] = u[j]);
		end;

	if found then
		writeln('Yes')
	else
		writeln('No');
end.
