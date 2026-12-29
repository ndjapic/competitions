program _E;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved
const
	NN = 200 * 1000;
var
	n, m, i, j: int32;
	ans: boolean;
	s, t: string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(s);
	readln(t);

	n := length(s);
	m := length(t);
	ans := n <= m;
	i := 1;

	for j := 1 to m do
		if ans then begin
			if i > n then
				ans := false
			else if s[i] = t[j] then
				inc(i)
			else if i < 3 then
				ans := false
			else if t[j] <> s[i-1] then
				ans := false
			else if t[j] <> s[i-2] then
				ans := false;
		end;

	if ans and (i > n) then
		writeln('Yes')
	else
		writeln('No');
end.
