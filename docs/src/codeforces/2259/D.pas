program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #unsolved #custom #sort
uses
	Generics.Collections, Generics.Defaults, math;
const
	NN = 200 * 1000;
var
	notc, tci, n, i, o, x: int32;
	a: array [1 .. NN] of int32;
	s: string;
	p: TList<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

function cmp(constref l, r: int32): int32;
begin
	Result := CompareValue(a[l], a[r]);
end;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	Randomize;

	readln(notc);
	for tci := 1 to notc do begin

		readln(n);
		setlength(s, n);

		p := TList<int32>.Create;
		try

			for i := 1 to n do begin
				read(a[i]);
				p.add(i);
				p.exchange(i-1, random(i));
			end;
			readln;
			p.Sort(TComparer<int32>.Construct(cmp));

			o := 0;
			x := 0;
			i := 0;

			while (o+2 < n) and (a[p[o]] = x) do begin
				s[i+1] := 'A';
				s[i+2] := 'B';
				s[i+3] := 'C';
				inc(i, 3);
				inc(o, 3);
				inc(x);
			end;

			if (o+1 < n) and (a[p[o+1]] = x) then begin
				s[i+1] := 'A';
				s[i+2] := 'B';
				inc(i, 2);
				inc(o, 2);
				inc(x);
			end;

			if (o+1 < n) and (a[p[o+1]] = x) then begin
				s[i+1] := 'A';
				s[i+2] := 'C';
				inc(i, 2);
				inc(o, 2);
				inc(x);
			end;

			if (o+1 < n) and (a[p[o+1]] = x) then begin
				s[i+1] := 'B';
				s[i+2] := 'C';
				inc(i, 2);
				inc(o, 2);
				inc(x);
			end;

			if (o < n) and (a[p[o]] = x) then begin
				s[i+1] := 'C';
				inc(i);
				inc(o);
				inc(x);
			end;

			if (o < n) and (a[p[o]] = x) then begin
				s[i+1] := 'B';
				inc(i);
				inc(o);
				inc(x);
			end;

			while o < n do begin
				s[i+1] := 'A';
				inc(i);
				inc(o);
			end;

			writeln(s);

		finally
			p.Free;
		end;

	end;
end.
